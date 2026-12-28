module fo_scan
    !! Which modules a source defines and uses. The tokens come from FortFront,
    !! so a source with mistakes is scanned too and the compiler reports them.
    !! Of a source with preprocessor directives every branch counts, unless
    !! `scan_file_preprocessed` is asked.
    use, intrinsic :: iso_c_binding, only: c_long_long
    use, intrinsic :: iso_fortran_env, only: error_unit
    use buffers, only: buffer, open_buffer, put_text
    use fixed_form, only: make_free_form
    use fo_process, only: argv_push, process_run_argv_logged
    use fo_scan_cache, only: scan_cache_load, scan_cache_load_trusted, scan_cache_save, &
        scan_recall, scan_remember
    use fo_scan_types, only: scan_unit_t, MAX_DEPS, MAX_NAME, MAX_PATH
    use fo_source_files, only: source_files
    use fo_util, only: delete_tmpfile, make_tmpfile, read_text_file_alloc
    use fortcheck_input, only: is_fixed_form
    use fortcache_includes, only: include_closure, include_closure_t
    use fortran_tokens, only: k_end, k_name, k_symbol, read_tokens, spelling, statement, &
        statements, symbol_code, token
    use fortstd_string, only: string_list_t, to_lower
    use names, only: enter_text, open_names
    implicit none
    private

    public :: scan_unit_t, scan_file, scan_file_cached, scan_file_preprocessed, scan_source, scan_dir, &
        scan_dir_cached
    public :: is_slow_test, scan_provides_name
    public :: MAX_NAME, MAX_PATH, scan_file_parse_count

    integer, save :: parsed_files = 0

    !! Program units and what stands in them
    integer, parameter :: IN_MODULE = 1, IN_SUBMODULE = 2, IN_PROGRAM = 3, IN_PROCEDURE = 4, &
        IN_INTERFACE = 5, IN_BLOCK_DATA = 6
    integer, parameter :: MAX_DEPTH = 100

    type :: words_t
        integer :: abstract = 0, block = 0, data = 0, end = 0, function = 0, interface = 0, &
            intrinsic = 0, module = 0, procedure = 0, program = 0, submodule = 0, &
            subroutine = 0, use = 0, include = 0
    end type words_t
    type(words_t), save :: w
    integer, parameter :: N_PREFIXES = 16
    integer, save :: prefix(N_PREFIXES)     !! words in front of FUNCTION or SUBROUTINE

    type :: walk_t
        !! The state between two statements.
        integer :: inside(MAX_DEPTH) = 0
        integer :: depth = 0
        integer :: modules = 0, submodules = 0, others = 0
        logical :: is_uneven = .false.      !! branches of the preprocessor repeat a header
        character(len=MAX_NAME) :: module = ''
        character(len=:), allocatable :: text
        integer :: place = 1, line = 1, line_start = 1, skipped = 0
    end type walk_t

contains

    subroutine scan_file(filename, unit_info, ierr)
        !! ierr: the file cannot be read.
        character(len=*), intent(in) :: filename
        type(scan_unit_t), intent(out) :: unit_info
        integer, intent(out) :: ierr
        type(include_closure_t) :: closure

        call scan_contents(filename, filename, unit_info, ierr)
        if (ierr /= 0) return
        call include_closure(filename, '', [' '], [' '], .false., closure)
        unit_info%stands_alone = len_trim(closure%digest) == 0 .and. &
            .not. (closure%unresolved .or. closure%time_macros .or. closure%differs)
    end subroutine scan_file

    subroutine scan_source(text, filename, unit_info)
        !! `text`: of an editor instead of the one in the file.
        character(len=*), intent(in) :: text, filename
        type(scan_unit_t), intent(out) :: unit_info

        call reset_scan_unit(filename, unit_info)
        !$omp critical (fo_scan_tokens)
        call scan_text(text, is_fixed_form(trim(filename), text), unit_info)
        !$omp end critical (fo_scan_tokens)
    end subroutine scan_source

    subroutine scan_contents(contents, filename, unit_info, ierr)
        !! `contents`: the file to read, `filename`: the source it stands for.
        character(len=*), intent(in) :: contents, filename
        type(scan_unit_t), intent(out) :: unit_info
        integer, intent(out) :: ierr
        character(len=:), allocatable :: text

        !$omp atomic update
        parsed_files = parsed_files + 1
        call read_text_file_alloc(trim(contents), text, ierr)
        if (ierr /= 0) then
            write (error_unit, '(a)') 'fo: cannot open '//trim(contents)
            return
        end if
        call scan_source(text, filename, unit_info)
    end subroutine scan_contents

    integer function scan_file_parse_count() result(parsed)
        !$omp atomic read
        parsed = parsed_files
    end function scan_file_parse_count

    ! statements

    subroutine scan_text(text, is_fixed, unit_info)
        character(len=*), intent(in) :: text
        logical, intent(in) :: is_fixed
        type(scan_unit_t), intent(inout) :: unit_info
        type(buffer), save :: source
        type(walk_t) :: walk
        integer :: i, k

        call enter_words()
        call open_buffer(source, len(text) + 10)
        call put_text(source, text//achar(10)//achar(10))
        if (is_fixed) then
            call make_free_form(source)
            walk%skipped = 5        ! one blank instead of the columns 1 to 6
        end if
        allocate (character(len=source%length) :: walk%text)
        do k = 1, source%length
            walk%text(k:k) = source%c(k)
        end do
        call read_tokens(source)
        allocate (unit_info%smods(0))
        do i = 1, statements
            call scan_statement(statement(i)%first, walk, unit_info)
        end do
        unit_info%defines_module = walk%modules > 0
        unit_info%has_other_units = walk%is_uneven .or. walk%depth > 0 .or. &
            (walk%modules + walk%submodules > 0 .and. walk%others > 0)
        ! The names of .smod files are those of the parts of one module.
        unit_info%smods_certain = .not. walk%is_uneven .and. walk%submodules < 2 .and. &
            .not. (walk%submodules > 0 .and. walk%modules > 0)
        call sort_names(unit_info%smods)
    end subroutine scan_text

    subroutine enter_words()
        character(len=*), parameter :: prefixes(N_PREFIXES) = [character(len=13) :: 'pure', &
            'elemental', 'impure', 'recursive', 'non_recursive', 'simple', 'module', 'integer', &
            'real', 'complex', 'character', 'logical', 'type', 'class', 'double', 'precision']
        integer :: i

        call open_names(spelling)       ! others in this process use the table too
        call enter_text(spelling, 'abstract', w%abstract)
        call enter_text(spelling, 'block', w%block)
        call enter_text(spelling, 'data', w%data)
        call enter_text(spelling, 'end', w%end)
        call enter_text(spelling, 'function', w%function)
        call enter_text(spelling, 'include', w%include)
        call enter_text(spelling, 'interface', w%interface)
        call enter_text(spelling, 'intrinsic', w%intrinsic)
        call enter_text(spelling, 'module', w%module)
        call enter_text(spelling, 'procedure', w%procedure)
        call enter_text(spelling, 'program', w%program)
        call enter_text(spelling, 'submodule', w%submodule)
        call enter_text(spelling, 'subroutine', w%subroutine)
        call enter_text(spelling, 'use', w%use)
        do i = 1, N_PREFIXES
            call enter_text(spelling, trim(prefixes(i)), prefix(i))
        end do
    end subroutine enter_words

    subroutine scan_statement(t, walk, unit_info)
        !! `t`: its first token.
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        type(scan_unit_t), intent(inout) :: unit_info
        integer :: name, word

        if (token(t)%kind == k_end) return
        word = 0
        if (token(t)%kind == k_name) word = token(t)%value
        name = t + 1
        if (word == w%use .and. is_use(t)) then
            call add_use(t, walk, unit_info)
        else if (word == w%module .and. ends_after_name(t)) then
            if (is_word(name, w%procedure)) return
            call begin_unit(walk, IN_MODULE)
            walk%module = spelled(name)
            call add_unit(t, name, walk, unit_info)
            call add_module_provider(unit_info, trim(walk%module))
        else if (word == w%submodule .and. is_sign(name, '(')) then
            call begin_unit(walk, IN_SUBMODULE)
            walk%module = ''
            call add_submodule(t, walk, unit_info)
        else if (word == w%program .and. ends_after_name(t)) then
            call begin_unit(walk, IN_PROGRAM)
            call add_unit(t, name, walk, unit_info)
        else if (word == w%end) then
            call end_unit(t, walk)
        else if (word == w%interface .or. (word == w%abstract .and. is_word(name, w%interface))) then
            if (is_sign(name, '=') .or. is_sign(name, '(')) return
            if (word == w%interface .or. token(t + 2)%kind == k_end) call enter(walk, IN_INTERFACE)
        else if (word == w%block .and. is_word(name, w%data)) then
            call begin_unit(walk, IN_BLOCK_DATA)
            name = 0
            if (token(t + 2)%kind == k_name) name = t + 2
            call add_unit(t, name, walk, unit_info)
        else if (procedure_name(t) > 0) then
            call begin_procedure(t, walk, unit_info)
        else if (walk%depth == 0 .and. word /= w%include) then      ! a program without PROGRAM
            call begin_unit(walk, IN_PROGRAM)
            call add_unit(t, 0, walk, unit_info)
        end if
    end subroutine scan_statement

    logical function is_word(t, word)
        integer, intent(in) :: t, word
        is_word = token(t)%kind == k_name .and. token(t)%value == word
    end function is_word

    logical function is_sign(t, sign)
        integer, intent(in) :: t
        character(len=1), intent(in) :: sign
        is_sign = token(t)%kind == k_symbol .and. token(t)%value == symbol_code(sign, ' ')
    end function is_sign

    logical function is_double_colon(t)
        integer, intent(in) :: t
        is_double_colon = token(t)%kind == k_symbol .and. token(t)%value == symbol_code(':', ':')
    end function is_double_colon

    logical function ends_after_name(t)
        !! WORD NAME and nothing else
        integer, intent(in) :: t
        ends_after_name = .false.
        if (token(t + 1)%kind == k_name) ends_after_name = token(t + 2)%kind == k_end
    end function ends_after_name

    logical function is_use(t)
        integer, intent(in) :: t
        is_use = is_sign(t + 1, ',') .or. is_double_colon(t + 1)
        if (token(t + 1)%kind == k_name) is_use = token(t + 2)%kind == k_end .or. is_sign(t + 2, ',')
    end function is_use

    subroutine add_use(t, walk, unit_info)
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        type(scan_unit_t), intent(inout) :: unit_info
        integer :: name, line, column

        name = t + 1
        if (is_sign(name, ',')) then
            if (is_word(name + 1, w%intrinsic)) return
            name = name + 2
        end if
        if (is_double_colon(name)) name = name + 1
        if (token(name)%kind /= k_name) return
        call find_place(t, walk, line, column)
        call add_dep(unit_info, spelled(name), line, column)
    end subroutine add_use

    subroutine add_submodule(t, walk, unit_info)
        !! submodule (ancestor[:parent]) name
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        type(scan_unit_t), intent(inout) :: unit_info
        integer :: name, line, column
        character(len=:), allocatable :: ancestor

        call find_place(t, walk, line, column)
        ancestor = spelled(t + 2)
        call add_dep(unit_info, ancestor, line, column)
        name = t + 3
        if (is_sign(name, ':')) then
            call add_dep(unit_info, spelled(name + 1), line, column)
            name = name + 2
        end if
        call add_unit(t, name + 1, walk, unit_info)
        call add_smod(unit_info%smods, ancestor//'@'//spelled(name + 1))
    end subroutine add_submodule

    integer function procedure_name(t) result(name)
        !! Token with the name in the first statement of a procedure, 0: another statement
        integer, intent(in) :: t
        integer :: at, depth

        name = 0
        at = t
        do while (token(at)%kind == k_name)
            if (token(at)%value == w%function .or. token(at)%value == w%subroutine .or. &
                (token(at)%value == w%procedure .and. at > t)) then
                if (token(at + 1)%kind /= k_name) return
                if (token(at)%value == w%function .and. .not. is_sign(at + 2, '(')) return
                name = at + 1
                return
            end if
            if (all(prefix /= token(at)%value)) return
            at = at + 1
            if (is_sign(at, '*') .and. .not. is_sign(at + 1, '(')) at = at + 2        ! real*8
            if (is_sign(at, '*')) at = at + 1
            if (is_sign(at, '(')) then
                depth = 0
                do
                    if (token(at)%kind == k_end) return
                    if (is_sign(at, '(')) depth = depth + 1
                    if (is_sign(at, ')')) depth = depth - 1
                    at = at + 1
                    if (depth == 0) exit
                end do
            end if
        end do
    end function procedure_name

    subroutine begin_procedure(t, walk, unit_info)
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        type(scan_unit_t), intent(inout) :: unit_info
        integer :: name
        logical :: is_in_interface, has_body

        name = procedure_name(t)
        is_in_interface = .false.
        if (walk%depth > 0) is_in_interface = walk%inside(walk%depth) == IN_INTERFACE
        ! module procedure a, b: the names of an interface or a body in a submodule
        has_body = .not. is_word(name - 1, w%procedure)
        if (.not. has_body .and. is_in_interface) return
        if (is_in_interface .and. len_trim(walk%module) > 0) then
            ! pure module integer function f()
            if (any(token(t:name - 1)%kind == k_name .and. token(t:name - 1)%value == w%module)) &
                call add_smod(unit_info%smods, trim(walk%module))
        end if
        if (walk%depth == 0) then
            walk%others = walk%others + 1
            call add_unit(t, name, walk, unit_info)
        end if
        call enter(walk, IN_PROCEDURE)
    end subroutine begin_procedure

    subroutine begin_unit(walk, kind)
        !! Modules and programs stand in nothing.
        type(walk_t), intent(inout) :: walk
        integer, intent(in) :: kind
        if (walk%depth > 0) walk%is_uneven = .true.
        walk%depth = 0
        if (kind == IN_MODULE) walk%modules = walk%modules + 1
        if (kind == IN_SUBMODULE) walk%submodules = walk%submodules + 1
        if (kind == IN_PROGRAM .or. kind == IN_BLOCK_DATA) walk%others = walk%others + 1
        call enter(walk, kind)
    end subroutine begin_unit

    subroutine enter(walk, kind)
        type(walk_t), intent(inout) :: walk
        integer, intent(in) :: kind
        if (walk%depth == MAX_DEPTH) then
            walk%is_uneven = .true.
            return
        end if
        walk%depth = walk%depth + 1
        walk%inside(walk%depth) = kind
    end subroutine enter

    subroutine end_unit(t, walk)
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        integer :: kind

        kind = 0
        if (walk%depth == 0) return
        if (token(t + 1)%kind == k_end) kind = walk%inside(walk%depth)
        if (is_word(t + 1, w%module)) kind = IN_MODULE
        if (is_word(t + 1, w%submodule)) kind = IN_SUBMODULE
        if (is_word(t + 1, w%program)) kind = IN_PROGRAM
        if (is_word(t + 1, w%function) .or. is_word(t + 1, w%subroutine) .or. &
            is_word(t + 1, w%procedure)) kind = IN_PROCEDURE
        if (is_word(t + 1, w%interface)) kind = IN_INTERFACE
        if (is_word(t + 1, w%block) .and. is_word(t + 2, w%data)) kind = IN_BLOCK_DATA
        if (kind == 0) return
        ! Branches of the preprocessor and macros in front of FUNCTION make the
        ! others uneven, which the end of the module or program settles.
        if (walk%inside(walk%depth) == kind) then
            walk%depth = walk%depth - 1
        else if (kind <= IN_PROGRAM .or. kind == IN_BLOCK_DATA) then
            walk%depth = 0
        end if
        if (kind == IN_MODULE) walk%module = ''
    end subroutine end_unit

    subroutine add_unit(t, name, walk, unit_info)
        !! The first unit gives the file its name. A program behind it is noted too.
        !! `name`: token, 0 without one.
        integer, intent(in) :: t, name
        type(walk_t), intent(inout) :: walk
        type(scan_unit_t), intent(inout) :: unit_info
        logical :: is_first, is_a_program

        is_a_program = walk%depth > 0
        if (is_a_program) is_a_program = walk%inside(walk%depth) == IN_PROGRAM
        is_first = unit_info%source_line == 0
        if (is_first) call find_place(t, walk, unit_info%source_line, unit_info%source_column)
        if (is_a_program) then
            if (unit_info%is_program) return
            unit_info%is_program = .true.
            unit_info%program_name = 'main'
            if (name > 0) unit_info%program_name = spelled(name)
        else if (is_first .and. name > 0) then
            unit_info%module_name = spelled(name)
        end if
    end subroutine add_unit

    subroutine add_smod(names, name)
        character(len=2 * MAX_NAME + 1), allocatable, intent(inout) :: names(:)
        character(len=*), intent(in) :: name
        character(len=2 * MAX_NAME + 1) :: long
        long = name
        if (.not. any(names == long)) names = [names, long]
    end subroutine add_smod

    subroutine sort_names(names)
        character(len=*), intent(inout) :: names(:)
        character(len=len(names)) :: moved
        integer :: i, k
        do i = 2, size(names)
            moved = names(i)
            k = i - 1
            do while (k > 0)
                if (names(k) <= moved) exit
                names(k + 1) = names(k)
                k = k - 1
            end do
            names(k + 1) = moved
        end do
    end subroutine sort_names

    function spelled(t) result(text)
        integer, intent(in) :: t
        character(len=:), allocatable :: text
        integer :: i, first

        first = spelling%first(token(t)%value)
        allocate (character(len=spelling%first(token(t)%value + 1) - first) :: text)
        do i = 1, len(text)
            text(i:i) = spelling%text%c(first + i - 1)
        end do
    end function spelled

    subroutine find_place(t, walk, line, column)
        !! The tokens come in their order, so the lines are counted on from the last one.
        integer, intent(in) :: t
        type(walk_t), intent(inout) :: walk
        integer, intent(out) :: line, column

        do while (walk%place < token(t)%place)
            if (walk%text(walk%place:walk%place) == achar(10)) then
                walk%line = walk%line + 1
                walk%line_start = walk%place + 1
            end if
            walk%place = walk%place + 1
        end do
        line = walk%line
        column = token(t)%place - walk%line_start + 1 + walk%skipped
    end subroutine find_place

    ! files

    subroutine scan_file_preprocessed(filename, unit_info, ierr, preprocessor, &
            n_args)
        !! Scan the source as the compiler sees it: a file with preprocessor
        !! directives is run through `preprocessor` (a packed argv prefix such
        !! as `gfortran -E -cpp -P -DNAME -Iinc`; this routine appends
        !! `-o <temporary> <filename>`) so a `use` or module definition in an
        !! inactive branch is not reported. A file without directives is
        !! scanned as is. unit_info%filename stays the original path.
        character(len=*), intent(in) :: filename, preprocessor
        integer, intent(in) :: n_args
        type(scan_unit_t), intent(out) :: unit_info
        integer, intent(out) :: ierr
        character(len=:), allocatable :: packed
        character(len=MAX_PATH) :: scratch, log
        character(len=512) :: line
        integer :: funit, ios, count, exitcode, first
        logical :: directives

        directives = .false.
        open (newunit=funit, file=filename, status='old', iostat=ios)
        if (ios == 0) then
            do
                read (funit, '(a)', iostat=ios) line
                if (ios /= 0) exit
                first = verify(line, ' '//achar(9))
                if (first > 0) then
                    if (line(first:first) == '#') then
                        directives = .true.
                        exit
                    end if
                end if
            end do
            close (funit)
        end if
        if (.not. directives .or. n_args < 1) then
            call scan_file_cached(filename, unit_info, ierr)
            return
        end if
        call make_tmpfile('fo_cpp', scratch)
        call make_tmpfile('fo_cpp_log', log)
        packed = preprocessor
        count = n_args
        call argv_push(packed, count, '-o')
        call argv_push(packed, count, scratch)
        call argv_push(packed, count, filename)
        call process_run_argv_logged('', packed, count, log, .false., 120, exitcode)
        call delete_tmpfile(log)
        if (exitcode /= 0) then
            call delete_tmpfile(scratch)
            call reset_scan_unit(filename, unit_info)
            ierr = 1
            return
        end if
        call scan_contents(scratch, filename, unit_info, ierr)
        call delete_tmpfile(scratch)
    end subroutine scan_file_preprocessed

    subroutine scan_file_cached(filename, unit_info, ierr)
        !! What this process already knows of the file, if it has not changed.
        character(len=*), intent(in) :: filename
        type(scan_unit_t), intent(out) :: unit_info
        integer, intent(out) :: ierr
        integer(c_long_long) :: state(5)
        logical :: is_known

        ierr = 0
        call scan_recall(filename, unit_info, state, is_known)
        if (is_known) return
        call scan_file(filename, unit_info, ierr)
        if (ierr == 0) call scan_remember(filename, state, unit_info)
    end subroutine scan_file_cached

    subroutine scan_dir_cached(dirname, units, n_units, ierr)
        !! For a caller that knows that nothing in the folder has changed.
        character(len=*), intent(in) :: dirname
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n_units, ierr
        logical :: hit

        call scan_cache_load_trusted(dirname, units, hit)
        n_units = size(units)
        ierr = 0
        if (hit) then
            call mark_tests(dirname, units(:n_units))
        else
            call scan_dir(dirname, units, n_units, ierr)
        end if
    end subroutine scan_dir_cached

    subroutine mark_tests(dirname, units)
        !! Only the scanned folder and those in it decide. A package can itself
        !! stand in a folder `test`.
        character(len=*), intent(in) :: dirname
        type(scan_unit_t), intent(inout) :: units(:)
        integer :: i, start

        start = index(trim(dirname), '/', back=.true.) + 1
        if (start > len_trim(dirname)) &
            start = index(dirname(:start - 2), '/', back=.true.) + 1
        do i = 1, size(units)
            units(i)%is_test = is_test_path('/'//units(i)%filename(start:))
        end do
    end subroutine mark_tests

    subroutine scan_dir(dirname, units, n_units, ierr)
        character(len=*), intent(in) :: dirname
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n_units, ierr
        character(len=512), allocatable :: paths(:)
        type(string_list_t) :: files
        integer(c_long_long), allocatable :: states(:, :)
        logical, allocatable :: known(:)
        logical :: hit
        integer :: i, status

        n_units = 0
        call source_files(trim(dirname), files, ierr)
        do i = 1, files%n
            if (len(files%items(i)%s) > MAX_PATH) then
                write (error_unit, '(a,i0,a)') 'fo: source path exceeds ', &
                    MAX_PATH, ' characters: '//files%items(i)%s(1:80)//'...'
                ierr = 1
            end if
        end do
        if (ierr /= 0) then
            ierr = 1
            allocate (units(0))
            return
        end if
        allocate (units(files%n), paths(files%n), known(files%n), states(5, files%n))
        do i = 1, files%n
            paths(i) = files%items(i)%s
        end do
        call scan_cache_load(dirname, paths, units, states, known, hit)
        n_units = files%n
        if (hit) then
            call mark_tests(dirname, units)
            return
        end if
        n_units = 0
        do i = 1, files%n
            status = 0
            if (.not. known(i)) call scan_file(trim(paths(i)), units(i), status)
            if (status /= 0) cycle
            n_units = n_units + 1
            if (n_units /= i) units(n_units) = units(i)
        end do
        call mark_tests(dirname, units(:n_units))
        if (n_units == files%n) call scan_cache_save(dirname, paths, units, states)
    end subroutine scan_dir

    ! units

    logical function scan_provides_name(unit_info, name) result(provides)
        type(scan_unit_t), intent(in) :: unit_info
        character(len=*), intent(in) :: name
        integer :: i

        provides = trim(unit_info%module_name) == trim(name)
        if (provides) return
        if (.not. allocated(unit_info%additional_modules)) return
        do i = 1, size(unit_info%additional_modules)
            if (trim(unit_info%additional_modules(i)) /= trim(name)) cycle
            provides = .true.
            return
        end do
    end function scan_provides_name

    subroutine add_module_provider(unit_info, name)
        type(scan_unit_t), intent(inout) :: unit_info
        character(len=*), intent(in) :: name
        character(len=MAX_NAME), allocatable :: grown(:)
        integer :: n

        if (scan_provides_name(unit_info, name)) return
        if (len_trim(unit_info%module_name) == 0) then
            unit_info%module_name = name
        else
            n = size(unit_info%additional_modules)
            allocate (grown(n + 1))
            grown(:n) = unit_info%additional_modules
            grown(n + 1) = name
            call move_alloc(grown, unit_info%additional_modules)
        end if
    end subroutine add_module_provider

    subroutine reset_scan_unit(filename, unit_info)
        character(len=*), intent(in) :: filename
        type(scan_unit_t), intent(out) :: unit_info

        unit_info%filename = ''
        unit_info%module_name = ''
        allocate (unit_info%additional_modules(0))
        unit_info%program_name = ''
        unit_info%is_program = .false.
        unit_info%is_test = .false.
        unit_info%source_line = 0
        unit_info%source_column = 0
        unit_info%n_deps = 0
        allocate(unit_info%deps(MAX_DEPS), unit_info%dependency_lines(MAX_DEPS), &
            unit_info%dependency_columns(MAX_DEPS))
        unit_info%deps = ''
        unit_info%dependency_lines = 0
        unit_info%dependency_columns = 0
        unit_info%filename = filename
        unit_info%is_test = is_test_path(filename)
    end subroutine reset_scan_unit

    logical function is_test_path(path)
        !! A unit is a test iff it lives under a test directory, matching fpm's
        !! directory-based classification. A test_ filename prefix alone does NOT
        !! make a library source a test: src/utilities/test_shell_commands.f90 is
        !! a library module, and classifying it as a test would drop it from the
        !! library build and break the link of anything that uses it.
        character(len=*), intent(in) :: path

        character(len=512) :: clean

        clean = trim(path)
        is_test_path = index(clean, '/test/') > 0 .or. &
            index(clean, '/tests/') > 0
    end function is_test_path

    subroutine add_dep(unit_info, name, line, column)
        type(scan_unit_t), intent(inout) :: unit_info
        character(len=*), intent(in) :: name
        integer, intent(in), optional :: line, column

        integer :: i, capacity
        character(len=MAX_NAME), allocatable :: expanded(:)
        integer, allocatable :: lines(:), columns(:)

        ! skip duplicates
        do i = 1, unit_info%n_deps
            if (trim(unit_info%deps(i)) == trim(name)) return
        end do

        if (unit_info%n_deps == size(unit_info%deps)) then
            capacity = max(MAX_DEPS, 2*size(unit_info%deps))
            allocate(expanded(capacity), lines(capacity), columns(capacity))
            expanded = ''
            lines = 0
            columns = 0
            expanded(:unit_info%n_deps) = unit_info%deps
            lines(:unit_info%n_deps) = unit_info%dependency_lines
            columns(:unit_info%n_deps) = unit_info%dependency_columns
            call move_alloc(expanded, unit_info%deps)
            call move_alloc(lines, unit_info%dependency_lines)
            call move_alloc(columns, unit_info%dependency_columns)
        end if
        unit_info%n_deps = unit_info%n_deps + 1
        unit_info%deps(unit_info%n_deps) = name
        if (present(line)) unit_info%dependency_lines(unit_info%n_deps) = line
        if (present(column)) unit_info%dependency_columns(unit_info%n_deps) = column
    end subroutine add_dep

    logical function is_slow_test(name)
        character(len=*), intent(in) :: name

        character(len=MAX_NAME) :: lower_name
        integer :: n

        is_slow_test = .false.
        lower_name = name
        lower_name = to_lower(lower_name)
        n = len_trim(lower_name)
        if (n == 0) return

        ! matches *_slow or *_slow_*
        if (n >= 5) then
            if (lower_name(n - 4:n) == '_slow') then
                is_slow_test = .true.
                return
            end if
        end if
        if (index(trim(lower_name), '_slow_') > 0) then
            is_slow_test = .true.
        end if
    end function is_slow_test

end module fo_scan
