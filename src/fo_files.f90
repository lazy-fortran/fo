module fo_files
    !! The files of a build: their hashes and what they provide and use.
    !! Both are kept between runs and valid as long as size, times and number
    !! of the file stay the same.
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: iso_c_binding, only: c_ptr, c_loc, c_f_pointer
    use fo_text, only: joined, LINE
    use fortstd_hash, only: sha256_string
    use fortstd_map, only: str_map_t
    use fortstd_parallel, only: parallel_do, parallel_threads
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_info, file_info_t, file_read_all, folder_list, KIND_FILE, KIND_FOLDER, KIND_LINK
    implicit none
    private

    type, public :: source_t
        character(len=:), allocatable :: path
        character(len=:), allocatable :: stamp      ! size, times and number
        character(len=:), allocatable :: hash
        logical :: is_seen = .false.                ! looked at in this run
        logical :: is_there = .false.
        logical :: is_program = .false., is_scanned = .false.
        character(len=:), allocatable :: provides   ! modules, each between blanks, and #NAME for a C name
        character(len=:), allocatable :: uses       ! the same
        character(len=:), allocatable :: includes
        character(len=:), allocatable :: parent     ! module of a submodule
    end type source_t

    type, public :: files_t
        type(source_t), allocatable :: at(:)
        integer :: n = 0
        type(str_map_t) :: numbers
        integer(int64) :: saved = 0                 ! time of the kept state
    contains
        procedure :: number => files_number
        procedure :: look => files_look
        procedure :: write => files_write
        procedure :: read => files_read
    end type files_t

    type :: scan_t
        type(files_t), pointer :: files
        integer, allocatable :: which(:)
        character(len=:), allocatable :: macros     ! each between blanks
    end type scan_t

    public :: files_hash, files_scan, list_tree, stamp_of, is_source, is_fortran

contains

    integer function files_number(self, path) result(k)
        class(files_t), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(source_t), allocatable :: grown(:)
        integer(int64) :: v
        integer :: i
        if (self%numbers%get(path, v)) then
            k = int(v)
            return
        end if
        if (.not. allocated(self%at)) allocate (self%at(256))
        if (self%n == size(self%at)) then
            allocate (grown(2*self%n))
            do i = 1, self%n
                call move(self%at(i), grown(i))
            end do
            call move_alloc(grown, self%at)
        end if
        self%n = self%n + 1
        k = self%n
        self%at(k)%path = path
        call forget(self%at(k))
        self%at(k)%stamp = ''
        call self%numbers%set(path, int(k, int64))
    end function files_number

    subroutine move(from, to)
        type(source_t), intent(inout) :: from
        type(source_t), intent(out) :: to
        call move_alloc(from%path, to%path)
        call move_alloc(from%stamp, to%stamp)
        call move_alloc(from%hash, to%hash)
        call move_alloc(from%provides, to%provides)
        call move_alloc(from%uses, to%uses)
        call move_alloc(from%includes, to%includes)
        call move_alloc(from%parent, to%parent)
        to%is_seen = from%is_seen
        to%is_there = from%is_there
        to%is_program = from%is_program
        to%is_scanned = from%is_scanned
    end subroutine move

    subroutine forget(f)
        type(source_t), intent(inout) :: f
        f%hash = ''
        f%provides = ''
        f%uses = ''
        f%includes = ''
        f%parent = ''
        f%is_scanned = .false.
        f%is_program = .false.
    end subroutine forget

    subroutine files_look(self, path, k)
        !! Asks the system once in a run whether the file has changed.
        class(files_t), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(out) :: k
        character(len=:), allocatable :: stamp
        k = self%number(path)
        if (self%at(k)%is_seen) return
        self%at(k)%is_seen = .true.
        call stamp_of(path, stamp, self%saved)
        self%at(k)%is_there = len(stamp) > 0
        if (stamp == self%at(k)%stamp .and. len(stamp) > 0) return
        call forget(self%at(k))
        self%at(k)%stamp = stamp
    end subroutine files_look

    subroutine stamp_of(path, stamp, saved)
        !! Empty if there is no such file. A file that changed close to the time
        !! `saved` can change again without another time, so its stamp has a "?"
        !! and is equal to none that was kept.
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: stamp
        integer(int64), intent(in) :: saved
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=90) :: text
        call file_info(path, info, status)
        stamp = ''
        if (.not. status%ok()) return
        if (info%kind /= KIND_FILE) return
        write (text, '(i0,3(":",i0))') info%size, info%modified, info%changed, info%id
        stamp = trim(text)
        if (saved > 0 .and. max(info%modified, info%changed) > saved - 20000000_int64) stamp = stamp // '?'
    end subroutine stamp_of

    subroutine files_write(self, text)
        !! One line for each file that was looked at.
        class(files_t), intent(in) :: self
        character(len=:), allocatable, intent(out) :: text
        character, parameter :: T = achar(9)
        character(len=:), allocatable :: one
        character(len=2) :: flags
        integer :: k, n, pass
        do pass = 1, 2
            n = 0
            do k = 1, self%n
                associate (f => self%at(k))
                    if (.not. f%is_seen .or. .not. f%is_there) cycle
                    flags = merge('p', '-', f%is_program) // merge('s', '-', f%is_scanned)
                    one = f%path // T // f%stamp // T // f%hash // T // flags // T // f%provides // T // f%uses // T // &
                        f%includes // T // f%parent // LINE
                    if (pass == 2) text(n + 1:n + len(one)) = one
                    n = n + len(one)
                end associate
            end do
            if (pass == 1) allocate (character(len=n) :: text)
        end do
    end subroutine files_write

    subroutine files_read(self, text)
        class(files_t), intent(inout) :: self
        character(len=*), intent(in) :: text
        integer :: first, last, k, i, a, b
        first = 1
        do while (first <= len(text))
            last = first + index(text(first:), LINE) - 2
            a = first
            do i = 1, 8
                b = index(text(a:last), achar(9))
                if (b == 0) then
                    b = last
                else
                    b = a + b - 2
                end if
                select case (i)
                case (1)
                    k = self%number(text(a:b))
                case (2)
                    self%at(k)%stamp = text(a:b)
                case (3)
                    self%at(k)%hash = text(a:b)
                case (4)
                    self%at(k)%is_program = text(a:a) == 'p'
                    self%at(k)%is_scanned = text(b:b) == 's'
                case (5)
                    self%at(k)%provides = text(a:b)
                case (6)
                    self%at(k)%uses = text(a:b)
                case (7)
                    self%at(k)%includes = text(a:b)
                case (8)
                    self%at(k)%parent = text(a:b)
                end select
                a = b + 2
            end do
            first = last + 2
        end do
    end subroutine files_read

    subroutine files_hash(files, which)
        !! Hashes those of the files that need it.
        type(files_t), intent(inout), target :: files
        integer, intent(in) :: which(:)
        call in_threads(files, which, '', .false.)
    end subroutine files_hash

    subroutine files_scan(files, which, macros)
        !! Reads what the files provide and use, and hashes them.
        type(files_t), intent(inout), target :: files
        integer, intent(in) :: which(:)
        character(len=*), intent(in) :: macros
        call in_threads(files, which, macros, .true.)
    end subroutine files_scan

    subroutine in_threads(files, which, macros, scans)
        type(files_t), intent(inout), target :: files
        integer, intent(in) :: which(:)
        character(len=*), intent(in) :: macros
        logical, intent(in) :: scans
        type(scan_t), target :: work
        integer :: k, n
        allocate (work%which(size(which)))
        n = 0
        do k = 1, size(which)
            if (.not. files%at(which(k))%is_there) cycle
            if (scans .and. files%at(which(k))%is_scanned) cycle
            if (.not. scans .and. len(files%at(which(k))%hash) > 0) cycle
            n = n + 1
            work%which(n) = which(k)
        end do
        if (n == 0) return
        work%files => files
        work%macros = macros
        if (scans) then
            call parallel_do(scan_step, int(n, int64), parallel_threads(int(n, int64), 4_int64), c_loc(work), uneven=.true.)
        else
            call parallel_do(hash_step, int(n, int64), parallel_threads(int(n, int64), 4_int64), c_loc(work), uneven=.true.)
        end if
    end subroutine in_threads

    subroutine hash_step(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(scan_t), pointer :: work
        character(len=:), allocatable :: text
        type(status_t) :: status
        call c_f_pointer(context, work)
        associate (f => work%files%at(work%which(item)))
            call file_read_all(f%path, text, status)
            if (status%ok()) call digest(text, f%hash)
        end associate
        if (thread < 0) return
    end subroutine hash_step

    subroutine digest(text, hash)
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: hash
        character(len=64) :: hex
        hex = sha256_string(text)
        hash = hex
    end subroutine digest

    subroutine scan_step(item, thread, context)
        integer(int64), intent(in) :: item
        integer, intent(in) :: thread
        type(c_ptr), intent(in) :: context
        type(scan_t), pointer :: work
        character(len=:), allocatable :: text
        type(status_t) :: status
        call c_f_pointer(context, work)
        associate (f => work%files%at(work%which(item)))
            call file_read_all(f%path, text, status)
            if (status%ok()) then
                call digest(text, f%hash)
                call scan(text, work%macros, f)
                f%is_scanned = .true.
            end if
        end associate
        if (thread < 0) return
    end subroutine scan_step

    subroutine scan(text, macros, f)
        character(len=*), intent(in) :: text, macros
        type(source_t), intent(inout) :: f
        integer, parameter :: DEEPEST = 64
        integer :: first, last, a, b, depth, colon
        logical :: skips(0:DEEPEST), known(0:DEEPEST), is_c, has_c_names, in_interface
        character(len=:), allocatable :: procedure_name
        character(len=:), allocatable :: s, name, rest
        character :: c

        f%provides = ' '
        f%uses = ' '
        f%includes = ''
        is_c = .not. is_fortran(f%path) .and. index(f%path, '.inc') == 0
        has_c_names = index(text, 'bind') > 0 .or. index(text, 'BIND') > 0 .or. index(text, 'Bind') > 0
        in_interface = .false.
        procedure_name = ''
        depth = 0
        skips = .false.
        known = .false.
        first = 1
        do while (first <= len(text))
            last = index(text(first:), LINE)
            if (last == 0) then
                last = len(text)
            else
                last = first + last - 2
            end if
            a = first
            first = last + 2
            do while (a <= last)
                if (text(a:a) /= ' ' .and. text(a:a) /= achar(9)) exit
                a = a + 1
            end do
            if (a > last) cycle
            c = text(a:a)
            if (c == '#') then
                call directive(text(a + 1:last))
                cycle
            end if
            if (skips(depth) .or. is_c) cycle
            if (has_c_names .and. c /= '!') call c_name(text(a:last))
            if (index('uUmMsSpPiI', c) == 0 .or. last - a < 4) cycle
            b = last
            if (text(b:b) == achar(13)) b = b - 1
            select case (c)
            case ('u', 'U')
                s = to_lower(text(a:min(b, a + 200)))
                if (s(1:3) /= 'use' .or. index(' ,:', s(4:4)) == 0) cycle
                colon = index(s, '::')
                if (colon > 0 .and. colon < index(s // 'only', 'only')) then
                    if (index(s(:colon), 'intrinsic') > 0 .and. index(s(:colon), 'non_intrinsic') == 0) cycle
                    rest = s(colon + 2:)
                else
                    rest = s(4:)
                end if
                call take_name(rest, name)
                if (len(name) > 0 .and. index(f%uses, ' ' // name // ' ') == 0) f%uses = f%uses // name // ' '
            case ('m', 'M')
                s = to_lower(text(a:min(b, a + 200)))
                if (len(s) < 8) cycle
                if (s(1:7) /= 'module ') cycle
                rest = s(8:)
                call take_name(rest, name)
                if (len(name) == 0 .or. .not. ends(rest)) cycle
                f%provides = f%provides // name // ' '
            case ('s', 'S')
                s = to_lower(text(a:min(b, a + 200)))
                if (len(s) < 12) cycle
                if (s(1:9) /= 'submodule' .or. index(' (', s(10:10)) == 0) cycle
                colon = index(s, '(')
                if (colon == 0) cycle
                rest = s(colon + 1:)
                call take_name(rest, name)
                f%parent = name
                if (index(f%uses, ' ' // name // ' ') == 0) f%uses = f%uses // name // ' '
                rest = adjustl(rest)
                if (rest(1:1) == ':') then
                    rest = rest(2:)
                    call take_name(rest, name)
                    f%uses = f%uses // f%parent // '@' // name // ' '
                end if
                rest = rest(index(rest, ')') + 1:)
                call take_name(rest, name)
                f%provides = f%provides // f%parent // '@' // name // ' '
            case ('p', 'P')
                s = to_lower(text(a:min(b, a + 200)))
                if (len(s) < 9) cycle
                if (s(1:8) /= 'program ') cycle
                rest = s(9:)
                call take_name(rest, name)
                if (len(name) > 0 .and. ends(rest)) f%is_program = .true.
            case ('i', 'I')
                s = to_lower(text(a:min(b, a + 7)))
                if (len(s) < 8) cycle
                if (s(1:7) /= 'include') cycle
                call take_file(text(a + 7:b))
            end select
        end do
        if (is_c) call c_calls()

    contains

        subroutine c_calls()
            !! Names in front of a parenthesis. Those that Fortran provides count.
            type(str_map_t) :: known_names
            integer :: i, n
            character(len=*), parameter :: LETTERS = &
                'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'
            i = 1
            do
                n = index(text(i:), '(')
                if (n == 0) exit
                i = i + n
                n = i - 2
                do while (n > 0)
                    if (index(LETTERS, text(n:n)) == 0) exit
                    n = n - 1
                end do
                if (i - 2 - n < 3) cycle
                if (known_names%has(text(n + 1:i - 2))) cycle
                call known_names%set(text(n + 1:i - 2), 1_int64)
                f%uses = f%uses // '#' // text(n + 1:i - 2) // ' '
            end do
        end subroutine c_calls

        subroutine directive(d)
            character(len=*), intent(in) :: d
            character(len=:), allocatable :: t, word
            logical :: answer, sure
            t = trim(adjustl(d))
            if (len(t) == 0) return
            if (t(len(t):) == achar(13)) t = t(:len(t) - 1)
            word = t(:index(t // ' ', ' ') - 1)
            t = adjustl(t(min(len(t) + 1, len(word) + 1):))
            select case (word)
            case ('include')
                if (.not. skips(depth)) call take_file(t)
            case ('ifdef', 'ifndef', 'if')
                depth = min(depth + 1, DEEPEST)
                call judge(word, trim(t), answer, sure)
                skips(depth) = skips(depth - 1) .or. (sure .and. .not. answer)
                known(depth) = sure .and. answer
                if (.not. sure) known(depth) = .false.
            case ('elif')
                if (depth == 0) return
                call judge('if', trim(t), answer, sure)
                skips(depth) = skips(depth - 1) .or. known(depth) .or. (sure .and. .not. answer)
                known(depth) = known(depth) .or. (sure .and. answer)
            case ('else')
                if (depth == 0) return
                skips(depth) = skips(depth - 1) .or. known(depth)
            case ('endif')
                depth = max(0, depth - 1)
            end select
        end subroutine directive

        subroutine judge(word, condition, answer, sure)
            !! A condition with several terms is not judged, and all its
            !! branches count.
            character(len=*), intent(in) :: word, condition
            logical, intent(out) :: answer, sure
            character(len=:), allocatable :: t
            logical :: is_not
            answer = .false.
            sure = .true.
            t = condition
            is_not = word == 'ifndef'
            if (word == 'if') then
                if (t == '0' .or. t == '1') then
                    answer = t == '1'
                    return
                end if
                if (t(1:min(1, len(t))) == '!') then
                    is_not = .true.
                    t = trim(adjustl(t(2:)))
                end if
                sure = index(t, 'defined') == 1 .and. index(t, '&') + index(t, '|') + index(t, '!') == 0
                if (.not. sure) return
                t = trim(adjustl(t(8:)))
                if (t(1:min(1, len(t))) == '(') t = trim(adjustl(t(2:index(t // ')', ')') - 1)))
            end if
            if (scan_blank(t) > 0) t = t(:scan_blank(t) - 1)
            if (len(t) > 1) then
                ! what the compiler or the system may define itself is unknown
                if (t(1:1) == '_' .and. index(macros, ' ' // t // ' ') == 0) sure = .false.
            end if
            answer = index(macros, ' ' // t // ' ') > 0 .neqv. is_not
        end subroutine judge

        subroutine c_name(line_)
            !! Names that Fortran and C share: given by a procedure, needed by
            !! an interface.
            character(len=*), intent(in) :: line_
            character(len=:), allocatable :: s, name, rest
            character :: quote
            integer :: at, k, n
            s = to_lower(line_)
            if (index(s, 'end') == 1) then
                if (index(adjustl(s(4:)), 'interface') == 1) in_interface = .false.
                return
            end if
            if (index(s, 'interface') == 1 .or. index(s, 'abstract interface') == 1) in_interface = .true.
            do k = 1, 2
                if (k == 1) at = index(' ' // s, ' function ')
                if (k == 2) at = index(' ' // s, ' subroutine ')
                if (at == 0) cycle
                rest = s(at + merge(9, 11, k == 1):)
                call take_name(rest, name)
                if (len(name) > 0) procedure_name = name
            end do
            at = index(s, 'bind(')
            if (at == 0) at = index(s, 'bind (')
            if (at == 0) return
            if (index(s, 'type') == 1 .or. index(s, 'enum') == 1 .or. index(s(:at), '::') > 0 .or. index(s(:at), '!') > 0) return
            name = procedure_name
            n = index(s(at:), 'name')
            if (n > 0) then
                do k = at + n + 3, len(s)
                    if (s(k:k) == '"' .or. s(k:k) == "'") exit
                end do
                if (k >= len(s)) return
                quote = s(k:k)
                n = index(s(k + 1:), quote)
                if (n < 2) return
                name = trim(adjustl(line_(k + 1:k + n - 1)))
            end if
            if (len(name) == 0) return
            if (in_interface) then
                if (index(f%uses, ' #' // name // ' ') == 0) f%uses = f%uses // '#' // name // ' '
            else
                f%provides = f%provides // '#' // name // ' '
            end if
        end subroutine c_name

        subroutine take_file(s)
            character(len=*), intent(in) :: s
            character(len=:), allocatable :: t
            integer :: n
            t = adjustl(s)
            if (len_trim(t) < 3) return
            if (t(1:1) /= '"' .and. t(1:1) /= "'") return
            n = index(t(2:), t(1:1))
            if (n < 2) return
            f%includes = f%includes // t(2:n) // '|'
        end subroutine take_file

    end subroutine scan

    pure integer function scan_blank(t)
        character(len=*), intent(in) :: t
        scan_blank = index(t, ' ')
        if (index(t, '/*') > 0 .and. scan_blank == 0) scan_blank = index(t, '/*')
    end function scan_blank

    subroutine take_name(rest, name)
        !! The name at the start of `rest`, which is left with what follows.
        character(len=:), allocatable, intent(inout) :: rest
        character(len=:), allocatable, intent(out) :: name
        integer :: n
        rest = adjustl(rest)
        n = verify(rest, 'abcdefghijklmnopqrstuvwxyz0123456789_') - 1
        if (n < 0) n = len(rest)
        name = rest(:n)
        rest = rest(n + 1:)
        if (n == 0) return
        if (index('0123456789', name(1:1)) > 0) name = ''
    end subroutine take_name

    pure logical function ends(rest)
        !! Whether the statement has nothing more.
        character(len=*), intent(in) :: rest
        character(len=:), allocatable :: t
        t = adjustl(rest)
        ends = len_trim(t) == 0
        if (.not. ends) ends = index('!;' // achar(13), t(1:1)) > 0
    end function ends

    recursive subroutine list_tree(folder, paths)
        !! All files below, without folders whose name starts with a dot.
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(inout) :: paths
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        type(file_info_t) :: info
        integer :: k
        if (len(folder) == 0) then
            call folder_list('.', names, kinds, status)
        else
            call folder_list(folder, names, kinds, status)
        end if
        if (.not. status%ok()) return
        do k = 1, names%n
            if (names%items(k)%s(1:1) == '.') cycle
            if (kinds(k) == KIND_LINK) then
                call file_info(joined(folder, names%items(k)%s), info, status)
                kinds(k) = info%kind
                if (kinds(k) /= KIND_FILE) cycle        ! a linked folder can lead in a circle
            end if
            if (kinds(k) == KIND_FOLDER) then
                if (len(folder) == 0 .and. names%items(k)%s == 'build') cycle
                call list_tree(joined(folder, names%items(k)%s), paths)
            else if (kinds(k) == KIND_FILE) then
                call paths%push(joined(folder, names%items(k)%s))
            end if
        end do
    end subroutine list_tree

    pure logical function is_fortran(path)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: e
        e = path(index(path, '.', back=.true.) + 1:)
        select case (e)
        case ('f90', 'F90', 'f', 'F', 'for', 'FOR', 'f03', 'F03', 'f08', 'F08', 'f18', 'F18', 'f95', 'F95', 'ftn')
            is_fortran = .true.
        case default
            is_fortran = .false.
        end select
    end function is_fortran

    pure logical function is_source(path)
        character(len=*), intent(in) :: path
        select case (path(index(path, '.', back=.true.) + 1:))
        case ('c', 'cpp', 'cc', 'cxx')
            is_source = .true.
        case default
            is_source = is_fortran(path)
        end select
    end function is_source

end module fo_files
