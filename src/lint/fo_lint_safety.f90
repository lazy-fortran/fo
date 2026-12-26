module fo_lint_safety
    !! Safe-profile checks of `fo lint`: FortFront's safety analysis over every
    !! project source in module dependency order. Each file reads the
    !! summaries of the modules it uses, so allocation, aliasing and race
    !! facts cross files and programs are checked from their entry points.
    !! Results are cached by the content of the file, the summaries it reads
    !! and the fo executable.
    use fortfront_safety, only: safety_check_file, safety_result_t, &
        safety_options_t, safety_code_name, summary_set_t, summary_read
    use fo_scan, only: scan_file, scan_unit_t, MAX_NAME
    use fo_cache, only: cache_store_root
    use fo_fs, only: fs_make_dir, fs_rename, fs_find_executable
    use fo_process, only: process_run_argv_logged, argv_push
    use fo_util, only: make_tmpfile
    use fo_process, only: process_self_executable
    use fo_util, only: read_text_file_alloc, make_sibling_tmpfile, delete_tmpfile, &
        json_int
    use fortstd_hash, only: sha256_file, sha256_string
    use fortstd_json_build, only: json_escape_string
    implicit none
    private

    public :: safety_finding_t, lint_safety_run, safety_text, safety_json
    public :: unsafe_inventory_t, safety_inventory_text

    type :: safety_finding_t
        character(len=:), allocatable :: file, message, category
        integer :: line = 0, column = 0, code = 0
        logical :: definite = .false.
        !! A possible finding of a kind the file marks with !$fo unsafe(kind).
        logical :: marked = .false.
    end type safety_finding_t

    type :: unsafe_inventory_t
        !! Marked: `!$fo unsafe(kind): reason` entries per kind. Unmarked:
        !! sites that would need a marker under the safe profile.
        integer :: marked(4) = 0, unmarked(4) = 0
        character(len=:), allocatable :: reasons
        integer :: files = 0, parsed = 0
        !! Procedures with goto, entry and similar, about which nothing is reported.
        integer :: unsound = 0
    end type unsafe_inventory_t

    character(len=12), parameter :: ffi_tokens(4) = [character(len=12) :: &
        'bind(c', 'type(c_ptr)', 'c_f_pointer', 'c_loc(']

    type :: string_box_t
        character(len=:), allocatable :: s
    end type string_box_t

    type :: edges_t
        !! Files providing the modules one file uses.
        integer, allocatable :: to(:)
    end type edges_t

    character(len=*), parameter :: KINDS(4) = ['ffi    ', 'pointer', 'global ', &
        'omp    ']
    character(len=*), parameter :: CACHE_SCHEMA = 'fo-safety-v1'

contains

    subroutine lint_safety_run(files, n_files, wanted, library_roots, findings, &
            n_findings, inventory, error, dependency)
        !! dependency marks sources of fetched dependencies: they are
        !! analysed only for the summaries of modules the wanted files use,
        !! and never reported or counted.
        character(len=*), intent(in) :: files(:)
        integer, intent(in) :: n_files
        logical, intent(in) :: wanted(:), library_roots
        logical, intent(in), optional :: dependency(:)
        type(safety_finding_t), allocatable, intent(out) :: findings(:)
        integer, intent(out) :: n_findings
        type(unsafe_inventory_t), intent(out) :: inventory
        character(len=:), allocatable, intent(out) :: error
        type(scan_unit_t), allocatable :: units(:)
        type(safety_options_t) :: options
        type(safety_result_t) :: r
        integer, allocatable :: order(:), state(:)
        logical, allocatable :: is_dep(:), needed(:)
        type(edges_t), allocatable :: uses(:)
        integer :: i, k, n_order, ierr
        character(len=64) :: exe_digest
        character(len=4096) :: cache_dir, solver
        logical :: have_solver

        error = ''
        n_findings = 0
        allocate (findings(64))
        inventory%reasons = ''
        allocate (units(n_files), state(n_files), order(n_files))
        do i = 1, n_files
            call scan_file(trim(files(i)), units(i), ierr, allow_regex_fallback=.true.)
            if (ierr /= 0) units(i)%n_deps = 0
        end do
        call use_edges(units, n_files, uses)
        state = 0
        n_order = 0
        do i = 1, n_files
            call visit(i)
        end do
        allocate (is_dep(n_files), needed(n_files))
        is_dep = .false.
        if (present(dependency)) is_dep = dependency(:n_files)
        needed = .false.
        do i = 1, n_files
            if (.not. is_dep(i)) call closure(i, needed)
        end do
        needed = needed .or. .not. is_dep
        options%closed_world = .true.
        options%library_roots = library_roots
        call executable_digest(exe_digest)
        call fs_find_executable('z3', solver, have_solver)
        call cache_store_root(cache_dir)
        cache_dir = trim(cache_dir)//'/'//CACHE_SCHEMA
        call fs_make_dir(trim(cache_dir))
        block
            type(string_box_t), allocatable :: text(:)
            allocate (text(n_files))
            do i = 1, n_files
                text(i)%s = ''
            end do
            inventory%files = count(.not. is_dep)
            do k = 1, n_order
                i = order(k)
                if (.not. needed(i)) cycle
                call analyze(i, text, options, exe_digest, trim(cache_dir), r)
                if (.not. r%parsed) cycle
                text(i)%s = r%summary
                if (is_dep(i)) cycle
                inventory%parsed = inventory%parsed + 1
                call count_inventory(trim(files(i)), r%summary, inventory)
                if (.not. wanted(i)) cycle
                call collect(trim(files(i)), r)
                call ffi_convention(trim(files(i)), findings, n_findings)
            end do
        end block
    contains

        recursive subroutine visit(i)
            integer, intent(in) :: i
            integer :: d, j

            if (state(i) /= 0) return
            state(i) = 1
            do d = 1, size(uses(i)%to)
                j = uses(i)%to(d)
                call visit(j)
            end do
            state(i) = 2
            n_order = n_order + 1
            order(n_order) = i
        end subroutine visit

        subroutine collect(path, res)
            character(len=*), intent(in) :: path
            type(safety_result_t), intent(in) :: res
            type(safety_finding_t), allocatable :: grown(:)
            integer :: j

            do j = 1, size(res%diagnostics)
                if (n_findings == size(findings)) then
                    allocate (grown(2*size(findings)))
                    grown(1:n_findings) = findings(1:n_findings)
                    call move_alloc(grown, findings)
                end if
                n_findings = n_findings + 1
                findings(n_findings)%file = path
                findings(n_findings)%line = res%diagnostics(j)%span%start%line
                findings(n_findings)%column = res%diagnostics(j)%span%start%column
                findings(n_findings)%code = res%diagnostics(j)%code
                findings(n_findings)%definite = mod(res%diagnostics(j)%code, 2) == 1
                findings(n_findings)%message = res%diagnostics(j)%message
                findings(n_findings)%category = safety_code_name(res%diagnostics(j)%code)
                select case (res%diagnostics(j)%code)
                case (812)
                    findings(n_findings)%marked = index(res%summary, 'omp:') > 0
                case (816)
                    findings(n_findings)%marked = index(res%summary, 'pointer:') > 0
                end select
            end do
        end subroutine collect

        recursive subroutine closure(i, mark)
            !! Files whose summaries file i reads: everything it uses, directly
            !! or through other modules.
            integer, intent(in) :: i
            logical, intent(inout) :: mark(:)
            integer :: d, j

            do d = 1, size(uses(i)%to)
                j = uses(i)%to(d)
                if (mark(j)) cycle
                mark(j) = .true.
                call closure(j, mark)
            end do
        end subroutine closure

        subroutine analyze(i, text, opts, exe, dir, res)
            integer, intent(in) :: i
            type(string_box_t), intent(in) :: text(:)
            type(safety_options_t), intent(in) :: opts
            character(len=*), intent(in) :: exe, dir
            type(safety_result_t), intent(out) :: res
            logical, allocatable :: mark(:)
            character(len=:), allocatable :: imported, key
            character(len=64) :: digest
            integer :: j, m, status

            allocate (mark(n_files))
            mark = .false.
            call closure(i, mark)
            imported = ''
            do m = 1, n_order
                j = order(m)
                if (mark(j)) imported = imported//text(j)%s
            end do
            call sha256_file(trim(files(i)), digest, status)
            if (status /= 0) then
                allocate (res%diagnostics(0))
                res%summary = ''
                return
            end if
            key = sha256_string(CACHE_SCHEMA//':'//exe//':'// &
                merge('L', 'P', opts%library_roots)//':'// &
                merge('Z', '-', have_solver)//':'//trim(files(i))//':'// &
                digest//':'//sha256_string(imported))
            if (cache_load(dir//'/'//key, res)) return
            call safety_check_file(trim(files(i)), imported, res, opts)
            if (have_solver) call discharge(trim(solver), res)
            call cache_store(dir//'/'//key, res)
        end subroutine analyze

    end subroutine lint_safety_run

    subroutine discharge(solver, res)
        !! Findings the analysis left open with an obligation (818 contracts,
        !! 812 element writes of parallel iterations) are proven when z3
        !! finds the obligation unsatisfiable; proven ones are dropped.
        character(len=*), intent(in) :: solver
        type(safety_result_t), intent(inout) :: res
        logical, allocatable :: keep(:)
        character(len=512) :: script, output
        character(len=:), allocatable :: packed, answer
        integer :: k, j, n_args, unit, ios, exitcode, status

        if (.not. allocated(res%obligations)) return
        if (size(res%obligations) == 0) return
        allocate (keep(size(res%diagnostics)))
        keep = .true.
        do k = 1, size(res%obligations)
            call make_tmpfile('fo-safety-smt', script)
            call make_tmpfile('fo-safety-smt-out', output)
            open (newunit=unit, file=trim(script), status='replace', action='write', &
                iostat=ios)
            if (ios /= 0) cycle
            write (unit, '(a)') res%obligations(k)%smt
            close (unit)
            packed = ''
            n_args = 0
            call argv_push(packed, n_args, solver)
            call argv_push(packed, n_args, '-T:10')
            call argv_push(packed, n_args, '-smt2')
            call argv_push(packed, n_args, trim(script))
            call process_run_argv_logged('.', packed, n_args, trim(output), .false., &
                30, exitcode, heartbeat_s=0)
            call read_text_file_alloc(trim(output), answer, status)
            call delete_tmpfile(script)
            call delete_tmpfile(output)
            if (status /= 0) cycle
            if (index(adjustl(answer), 'unsat') /= 1) cycle
            do j = 1, size(res%diagnostics)
                if (res%diagnostics(j)%code /= res%obligations(k)%code) cycle
                if (res%diagnostics(j)%span%start%line /= res%obligations(k)%line) cycle
                if (res%diagnostics(j)%message /= res%obligations(k)%message) cycle
                keep(j) = .false.
            end do
        end do
        res%diagnostics = pack(res%diagnostics, keep)
    end subroutine discharge

    subroutine ffi_convention(path, findings, n_findings)
        !! C interoperability lives in modules named *_ffi that carry
        !! `!$fo unsafe(ffi): reason`; such a module is used only by its
        !! wrapper module (the name without _ffi) or other *_ffi modules.
        !! Violations in code without the marker are errors (831), in code
        !! with it warnings (832).
        character(len=*), intent(in) :: path
        type(safety_finding_t), allocatable, intent(inout) :: findings(:)
        integer, intent(inout) :: n_findings
        character(len=:), allocatable :: text, line, unit_name, used
        integer :: status, start, number, k, module_line
        logical :: in_ffi, marked, file_marked, unit_is_module

        call read_text_file_alloc(path, text, status)
        if (status /= 0) return
        file_marked = index(lower(text), '!$fo unsafe(ffi)') > 0
        unit_name = ''
        unit_is_module = .false.
        in_ffi = .false.
        marked = .false.
        module_line = 0
        number = 0
        start = 1
        do while (start <= len(text))
            call next_line(text, start, line)
            number = number + 1
            line = lower(adjustl(line))
            if (index(line, 'module ') == 1 .and. index(line, 'procedure') == 0) then
                if (in_ffi .and. .not. marked) call add('module '//unit_name// &
                    ' holds C interoperability without !$fo unsafe(ffi): reason', &
                    module_line, .true.)
                unit_name = word_after(line, 'module ')
                unit_is_module = .true.
                in_ffi = ends_with(unit_name, '_ffi')
                marked = .false.
                module_line = number
                cycle
            else if (index(line, 'program ') == 1 .or. index(line, 'submodule') == 1) then
                if (in_ffi .and. .not. marked) call add('module '//unit_name// &
                    ' holds C interoperability without !$fo unsafe(ffi): reason', &
                    module_line, .true.)
                unit_name = word_after(line, 'program ')
                unit_is_module = .false.
                in_ffi = .false.
                cycle
            end if
            if (index(line, '!$fo unsafe(ffi)') == 1) then
                marked = .true.
                cycle
            end if
            if (index(line, '!') == 1) cycle
            if (index(line, 'use ') == 1 .or. index(line, 'use,') == 1) then
                used = used_module_name(line)
                if (ends_with(used, '_ffi') .and. .not. in_ffi) then
                    if (.not. (unit_is_module .and. unit_name//'_ffi' == used)) &
                        call add('only the wrapper module '// &
                        used(1:len(used) - 4)//' may use '//used, number, &
                        .not. file_marked)
                end if
                cycle
            end if
            if (in_ffi) cycle
            do k = 1, 4
                if (index(line, trim(ffi_tokens(k))) > 0) then
                    call add(trim(ffi_tokens(k))//' outside a module named *_ffi', &
                        number, .not. file_marked)
                    exit
                end if
            end do
        end do
        if (in_ffi .and. .not. marked) call add('module '//unit_name// &
            ' holds C interoperability without !$fo unsafe(ffi): reason', &
            module_line, .true.)
    contains
        subroutine add(message, line_number, definite)
            character(len=*), intent(in) :: message
            integer, intent(in) :: line_number
            logical, intent(in) :: definite
            type(safety_finding_t), allocatable :: grown(:)

            if (n_findings == size(findings)) then
                allocate (grown(2*size(findings)))
                grown(1:n_findings) = findings(1:n_findings)
                call move_alloc(grown, findings)
            end if
            n_findings = n_findings + 1
            findings(n_findings)%file = path
            findings(n_findings)%line = line_number
            findings(n_findings)%column = 1
            findings(n_findings)%definite = definite
            findings(n_findings)%code = merge(831, 832, definite)
            findings(n_findings)%category = 'ffi'
            findings(n_findings)%marked = .not. definite
            findings(n_findings)%message = message
        end subroutine add
    end subroutine ffi_convention

    pure logical function ends_with(text, suffix)
        character(len=*), intent(in) :: text, suffix

        ends_with = .false.
        if (len(text) < len(suffix)) return
        ends_with = text(len(text) - len(suffix) + 1:) == suffix
    end function ends_with

    function word_after(line, keyword) result(word)
        character(len=*), intent(in) :: line, keyword
        character(len=:), allocatable :: word
        integer :: k

        word = adjustl(line(len(keyword) + 1:))
        k = scan(word, ' !')
        if (k > 0) word = word(1:k - 1)
        word = trim(word)
    end function word_after

    function used_module_name(line) result(name)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: name
        integer :: k

        name = adjustl(line(4:))
        if (name(1:1) == ',') then
            k = index(name, '::')
            if (k == 0) then
                name = ''
                return
            end if
            name = adjustl(name(k + 2:))
        else if (index(name, '::') == 1) then
            name = adjustl(name(3:))
        end if
        k = scan(name, ' ,!')
        if (k > 0) name = name(1:k - 1)
        name = trim(name)
    end function used_module_name

    subroutine use_edges(units, n, uses)
        !! For each file the other files that provide a module it uses, from
        !! one sorted table of module names rather than a search per use.
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n
        type(edges_t), allocatable, intent(out) :: uses(:)
        character(len=MAX_NAME), allocatable :: names(:)
        integer, allocatable :: owner(:), perm(:)
        integer :: i, k, m, lo, hi, mid, first
        character(len=MAX_NAME) :: key

        m = 0
        do i = 1, n
            m = m + 1
            if (allocated(units(i)%additional_modules)) m = m + &
                size(units(i)%additional_modules)
        end do
        allocate (names(m), owner(m))
        m = 0
        do i = 1, n
            if (len_trim(units(i)%module_name) > 0) then
                m = m + 1
                names(m) = lower(units(i)%module_name)
                owner(m) = i
            end if
            if (.not. allocated(units(i)%additional_modules)) cycle
            do k = 1, size(units(i)%additional_modules)
                if (len_trim(units(i)%additional_modules(k)) == 0) cycle
                m = m + 1
                names(m) = lower(units(i)%additional_modules(k))
                owner(m) = i
            end do
        end do
        call sort_names(names(:m), perm)
        names(:m) = names(perm)
        owner(:m) = owner(perm)
        allocate (uses(n))
        do i = 1, n
            allocate (uses(i)%to(0))
            do k = 1, units(i)%n_deps
                key = lower(units(i)%deps(k))
                if (len_trim(key) == 0) cycle
                lo = 1
                hi = m
                first = 0
                do while (lo <= hi)
                    mid = (lo + hi)/2
                    if (llt(names(mid), key)) then
                        lo = mid + 1
                    else
                        if (names(mid) == key) first = mid
                        hi = mid - 1
                    end if
                end do
                if (first == 0) cycle
                do mid = first, m
                    if (names(mid) /= key) exit
                    if (owner(mid) == i) cycle
                    if (any(uses(i)%to == owner(mid))) cycle
                    uses(i)%to = [uses(i)%to, owner(mid)]
                end do
            end do
        end do
    end subroutine use_edges

    recursive subroutine sort_names(names, perm)
        !! Stable merge sort permutation of names.
        character(len=*), intent(in) :: names(:)
        integer, allocatable, intent(out) :: perm(:)
        integer, allocatable :: left(:), right(:)
        integer :: n, h, a, b, k

        n = size(names)
        allocate (perm(n))
        if (n <= 1) then
            if (n == 1) perm(1) = 1
            return
        end if
        h = n/2
        call sort_names(names(1:h), left)
        call sort_names(names(h + 1:n), right)
        right = right + h
        a = 1
        b = 1
        do k = 1, n
            if (b > size(right)) then
                perm(k) = left(a)
                a = a + 1
            else if (a > size(left)) then
                perm(k) = right(b)
                b = b + 1
            else if (lle(names(left(a)), names(right(b)))) then
                perm(k) = left(a)
                a = a + 1
            else
                perm(k) = right(b)
                b = b + 1
            end if
        end do
    end subroutine sort_names

    pure function lower(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len_trim(text)) :: out
        integer :: i, c

        out = trim(text)
        do i = 1, len(out)
            c = iachar(out(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) out(i:i) = achar(c + 32)
        end do
    end function lower

    subroutine executable_digest(digest)
        !! Results depend on the analysis built into this executable.
        character(len=64), intent(out) :: digest
        character(len=4096) :: path
        logical :: found
        integer :: status

        digest = 'unknown'
        call process_self_executable(path, found)
        if (.not. found) return
        call sha256_file(trim(path), digest, status)
        if (status /= 0) digest = 'unknown'
    end subroutine executable_digest

    logical function cache_load(path, res)
        !! Cache record: `parsed N` with N diagnostics as tab-separated lines,
        !! then the summary text.
        character(len=*), intent(in) :: path
        type(safety_result_t), intent(out) :: res
        character(len=:), allocatable :: text, line
        integer :: status, start, finish, n, j, ios, t1, t2, t3

        cache_load = .false.
        allocate (res%diagnostics(0))
        res%summary = ''
        res%error = ''
        call read_text_file_alloc(path, text, status)
        if (status /= 0) return
        start = 1
        call next_line(text, start, line)
        if (index(line, 'parsed ') /= 1) return
        read (line(8:), *, iostat=ios) n
        if (ios /= 0 .or. n < 0) return
        deallocate (res%diagnostics)
        allocate (res%diagnostics(n))
        do j = 1, n
            call next_line(text, start, line)
            t1 = index(line, char(9))
            t2 = t1 + index(line(t1 + 1:), char(9))
            t3 = t2 + index(line(t2 + 1:), char(9))
            if (t1 == 0 .or. t2 == t1 .or. t3 == t2) return
            read (line(1:t1 - 1), *, iostat=ios) res%diagnostics(j)%code
            if (ios /= 0) return
            read (line(t1 + 1:t2 - 1), *, iostat=ios) res%diagnostics(j)%span%start%line
            if (ios /= 0) return
            read (line(t2 + 1:t3 - 1), *, iostat=ios) &
                res%diagnostics(j)%span%start%column
            if (ios /= 0) return
            res%diagnostics(j)%message = line(t3 + 1:)
        end do
        finish = len(text)
        res%summary = text(start:finish)
        res%parsed = .true.
        cache_load = .true.
    end function cache_load

    subroutine next_line(text, start, line)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: start
        character(len=:), allocatable, intent(out) :: line
        integer :: k

        line = ''
        if (start > len(text)) return
        k = index(text(start:), new_line('a'))
        if (k == 0) then
            line = text(start:)
            start = len(text) + 1
        else
            line = text(start:start + k - 2)
            start = start + k
        end if
    end subroutine next_line

    subroutine cache_store(path, res)
        character(len=*), intent(in) :: path
        type(safety_result_t), intent(in) :: res
        character(len=512) :: temporary
        character(len=:), allocatable :: record
        integer :: unit, ios, j

        if (.not. res%parsed) return
        record = 'parsed '//trim(json_int(size(res%diagnostics)))//new_line('a')
        do j = 1, size(res%diagnostics)
            record = record//trim(json_int(res%diagnostics(j)%code))//char(9)// &
                trim(json_int(res%diagnostics(j)%span%start%line))//char(9)// &
                trim(json_int(res%diagnostics(j)%span%start%column))//char(9)// &
                res%diagnostics(j)%message//new_line('a')
        end do
        record = record//res%summary
        call make_sibling_tmpfile(path, temporary)
        open (newunit=unit, file=trim(temporary), status='replace', access='stream', &
            form='unformatted', action='write', iostat=ios)
        if (ios /= 0) return
        write (unit, iostat=ios) record
        close (unit)
        if (ios /= 0 .or. fs_rename(trim(temporary), path) /= 0) &
            call delete_tmpfile(temporary)
    end subroutine cache_store

    subroutine count_inventory(path, summary, inventory)
        !! Marked entries from the summary; unmarked sites from the source:
        !! C interoperability outside a module named *_ffi, pointer entities,
        !! procedures that write module variables and parallel regions.
        character(len=*), intent(in) :: path, summary
        type(unsafe_inventory_t), intent(inout) :: inventory
        type(summary_set_t) :: set
        character(len=:), allocatable :: error, text
        integer :: i, j, k, status
        logical :: marked(4)

        call summary_read(summary, set, error)
        if (len(error) > 0) return
        do i = 1, set%nmod
            call add_marks(set%mods(i)%unsafe_kinds, marked)
            do j = 1, set%mods(i)%nproc
                associate (q => set%mods(i)%procs(j))
                    if (.not. q%sound) inventory%unsound = inventory%unsound + 1
                    if (allocated(q%unsafe_kinds)) call add_marks(q%unsafe_kinds, &
                        marked)
                    if (index(set%mods(i)%unsafe_kinds, 'global:') > 0) cycle
                    if (allocated(q%unsafe_kinds)) then
                        if (index(q%unsafe_kinds, 'global:') > 0) cycle
                    end if
                    do k = 1, q%nacc
                        if (index(q%access(k)%key, '@') == 1) cycle
                        if (index(q%access(k)%key, '::') == 0) cycle
                        if (iand(q%access(k)%bits, 2) == 0) cycle
                        if (len(q%access(k)%via) > 0) cycle
                        inventory%unmarked(3) = inventory%unmarked(3) + 1
                        exit
                    end do
                end associate
            end do
        end do
        call read_text_file_alloc(path, text, status)
        if (status /= 0) return
        call count_source_sites(text, summary, inventory)
    contains
        subroutine add_marks(list, seen)
            character(len=*), intent(in) :: list
            logical, intent(out) :: seen(4)
            integer :: kk, at
            character(len=:), allocatable :: rest, item

            seen = .false.
            rest = list
            do while (len(rest) > 0)
                at = index(rest, ';')
                if (at == 0) then
                    item = rest
                    rest = ''
                else
                    item = rest(1:at - 1)
                    rest = rest(at + 1:)
                end if
                do kk = 1, 4
                    if (index(item, trim(KINDS(kk))//':') == 1) then
                        inventory%marked(kk) = inventory%marked(kk) + 1
                        seen(kk) = .true.
                        inventory%reasons = inventory%reasons//trim(KINDS(kk))// &
                            ': '//item(len_trim(KINDS(kk)) + 2:)//' ('// &
                            base_name(path)//')'//new_line('a')
                    end if
                end do
            end do
        end subroutine add_marks
    end subroutine count_inventory

    subroutine count_source_sites(text, summary, inventory)
        character(len=*), intent(in) :: text, summary
        type(unsafe_inventory_t), intent(inout) :: inventory
        character(len=:), allocatable :: line, module_name
        integer :: start
        logical :: ffi_module, file_marked(4)

        file_marked(1) = index(summary, 'ffi:') > 0
        file_marked(2) = index(summary, 'pointer:') > 0
        file_marked(4) = index(summary, 'omp:') > 0
        module_name = ''
        ffi_module = .false.
        start = 1
        do while (start <= len(text))
            call next_line(text, start, line)
            line = lower(adjustl(line))
            if (index(line, 'module ') == 1 .and. index(line, 'procedure') == 0) then
                module_name = trim(line(8:))
                ffi_module = len(module_name) > 4
                if (ffi_module) ffi_module = &
                    module_name(len(module_name) - 3:) == '_ffi'
            end if
            if (index(line, '!$omp parallel') == 1 .and. .not. file_marked(4)) &
                inventory%unmarked(4) = inventory%unmarked(4) + 1
            if (index(line, '!') == 1) cycle
            if (.not. ffi_module .and. .not. file_marked(1) .and. &
                (index(line, 'bind(c') > 0 .or. index(line, 'c_f_pointer') > 0 .or. &
                index(line, 'type(c_ptr)') > 0 .or. index(line, 'c_loc(') > 0)) &
                inventory%unmarked(1) = inventory%unmarked(1) + 1
            if (.not. file_marked(2) .and. (index(line, ', pointer') > 0 .or. &
                index(line, ',pointer') > 0 .or. (index(line, ' => ') > 0 .and. &
                index(line, 'use ') /= 1 .and. index(line, 'associate') == 0 .and. &
                index(line, 'procedure') == 0))) &
                inventory%unmarked(2) = inventory%unmarked(2) + 1
        end do
    end subroutine count_source_sites

    pure function base_name(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name

        name = path(index(path, '/', back=.true.) + 1:)
    end function base_name

    function safety_text(findings, n) result(text)
        type(safety_finding_t), intent(in) :: findings(:)
        integer, intent(in) :: n
        character(len=:), allocatable :: text
        integer :: i

        text = ''
        do i = 1, n
            text = text//findings(i)%file//':'//trim(json_int(findings(i)%line))// &
                ':'//trim(json_int(findings(i)%column))//': '// &
                merge('error  ', 'warning', findings(i)%definite)
            text = trim(text)//' ['//trim(json_int(findings(i)%code))//' '// &
                findings(i)%category//'] '//findings(i)%message//new_line('a')
        end do
    end function safety_text

    function safety_json(findings, n) result(json)
        type(safety_finding_t), intent(in) :: findings(:)
        integer, intent(in) :: n
        character(len=:), allocatable :: json
        integer :: i

        json = '['
        do i = 1, n
            if (i > 1) json = json//','
            json = json//'{"file":"'//json_escape_string(findings(i)%file)// &
                '","line":'//trim(json_int(findings(i)%line))// &
                ',"column":'//trim(json_int(findings(i)%column))// &
                ',"code":'//trim(json_int(findings(i)%code))// &
                ',"category":"'//findings(i)%category// &
                '","severity":"'//trim(merge('error  ', 'warning', &
                findings(i)%definite))//'","message":"'// &
                json_escape_string(findings(i)%message)//'"}'
        end do
        json = json//']'
    end function safety_json

    function safety_inventory_text(inventory) result(text)
        type(unsafe_inventory_t), intent(in) :: inventory
        character(len=:), allocatable :: text
        integer :: k

        text = 'unsafe inventory ('//trim(json_int(inventory%parsed))//' of '// &
            trim(json_int(inventory%files))//' files analysed)'//new_line('a')// &
            'kind     marked  unmarked sites'//new_line('a')
        do k = 1, 4
            text = text//KINDS(k)//'  '//pad(inventory%marked(k), 6)//'  '// &
                pad(inventory%unmarked(k), 14)//new_line('a')
        end do
        if (len(inventory%reasons) > 0) text = text//'reasons:'//new_line('a')// &
            inventory%reasons
    contains
        function pad(value, width) result(out)
            integer, intent(in) :: value, width
            character(len=width) :: out

            write (out, '(i0)') value
            out = adjustr(out)
        end function pad
    end function safety_inventory_text

end module fo_lint_safety
