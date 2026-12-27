module fo_diagnostics
    implicit none
    private
    public :: diagnostic_t, diagnostic_from_log, is_runner_crash
    public :: array_temporary_warnings_from_log

    !> Log line before compiler output whose file names are relative to the
    !> directory it names (relocatable compiles run in the project root).
    character(len=*), parameter, public :: COMPILE_DIRECTORY_LINE = &
        'fo: compile directory: '
    !> Log line a test command writes when its build fails, so the report
    !> names a build failure instead of a failed test.
    character(len=*), parameter, public :: BUILD_FAILED_LINE = &
        'fo: build failed before the tests ran'

    type :: diagnostic_t
        character(len=32) :: kind = 'backend'
        character(len=256) :: file = ''
        integer :: line = 0
        integer :: column = 0
        character(len=128) :: target = ''
        character(len=512) :: message = ''
        character(len=256) :: hint = ''
        character(len=256) :: rerun = ''
        character(len=512) :: log_path = ''
    end type diagnostic_t

contains

    subroutine array_temporary_warnings_from_log(log_file, warnings, n_warnings)
        character(len=*), intent(in) :: log_file
        type(diagnostic_t), intent(out) :: warnings(:)
        integer, intent(out) :: n_warnings

        character(len=512) :: line, directory
        character(len=256) :: current_file, parsed_file
        integer :: current_line, current_column, parsed_line, parsed_column
        integer :: u, iostat
        logical :: has_location

        n_warnings = 0
        directory = ''
        current_file = ''
        current_line = 0
        current_column = 0
        open (newunit=u, file=log_file, status='old', iostat=iostat)
        if (iostat /= 0) return
        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            if (names_compile_directory(line, directory)) cycle
            call parse_location_line(line, parsed_file, parsed_line, &
                parsed_column, has_location)
            if (has_location) then
                current_file = file_in_directory(parsed_file, directory)
                current_line = parsed_line
                current_column = parsed_column
            end if
            if (index(line, 'Warning:') == 0) cycle
            if (index(line, 'array temporary') == 0 .and. &
                index(line, 'array temporaries') == 0) cycle
            if (n_warnings >= size(warnings)) exit
            n_warnings = n_warnings + 1
            warnings(n_warnings)%kind = 'array-temporary'
            warnings(n_warnings)%file = current_file
            warnings(n_warnings)%line = current_line
            warnings(n_warnings)%column = current_column
            warnings(n_warnings)%message = trim(adjustl(line))
            warnings(n_warnings)%log_path = log_file
        end do
        close (u)
    end subroutine array_temporary_warnings_from_log

    subroutine diagnostic_from_log(kind, log_file, rerun, diag)
        character(len=*), intent(in) :: kind, log_file, rerun
        type(diagnostic_t), intent(out) :: diag

        character(len=512) :: line, fallback, directory
        character(len=256) :: current_file, parsed_file
        integer :: current_line, current_column, parsed_line, parsed_column
        integer :: u, iostat, best_priority
        logical :: has_location, selected, build_failed
        character(len=128) :: failed_step
        !! The best line apart from a test runner's exit report, which a
        !! failed build reports in place of its compiler diagnostic.
        type(diagnostic_t) :: compiler
        character(len=512) :: compiler_fallback
        integer :: compiler_priority

        diag%kind = kind
        diag%log_path = log_file
        diag%rerun = rerun
        diag%hint = default_hint(kind)
        fallback = ''
        directory = ''
        current_file = ''
        current_line = 0
        current_column = 0
        best_priority = 0
        build_failed = .false.
        failed_step = ''
        compiler_fallback = ''
        compiler_priority = 0

        open (newunit=u, file=log_file, status='old', iostat=iostat)
        if (iostat == 0) then
            do
                read (u, '(a)', iostat=iostat) line
                if (iostat /= 0) exit
                if (names_compile_directory(line, directory)) cycle
                if (trim(line) == BUILD_FAILED_LINE) then
                    build_failed = .true.
                    cycle
                end if
                if (len_trim(failed_step) == 0) &
                    call ninja_failed_step(line, failed_step)

                call parse_location_line(line, parsed_file, parsed_line, &
                    parsed_column, has_location)
                if (has_location) then
                    current_file = file_in_directory(parsed_file, directory)
                    current_line = parsed_line
                    current_column = parsed_column
                end if

                call consider_log_line(line, diag%message, fallback, &
                    best_priority, selected)
                if (selected .and. len_trim(current_file) > 0) then
                    diag%file = current_file
                    diag%line = current_line
                    diag%column = current_column
                end if
                if (index(line, 'fo: test target ') > 0) cycle
                call consider_log_line(line, compiler%message, compiler_fallback, &
                    compiler_priority, selected)
                if (selected .and. len_trim(current_file) > 0) then
                    compiler%file = current_file
                    compiler%line = current_line
                    compiler%column = current_column
                end if
            end do
            close (u)
        end if

        if (len_trim(diag%message) == 0) diag%message = fallback
        if (len_trim(diag%message) == 0) then
            diag%message = 'backend returned nonzero status'
        end if

        diag%target = infer_target(diag%message)
        if (trim(kind) == 'test' .and. build_failed) then
            if (len_trim(compiler%message) > 0) then
                diag%message = compiler%message
                diag%file = compiler%file
                diag%line = compiler%line
                diag%column = compiler%column
            end if
            diag%kind = 'build'
            diag%hint = default_hint('build')
            diag%target = failed_step
        end if
        if (is_linker_error(diag%message)) then
            diag%hint = 'check LIBRARY_PATH and link = [...] in fpm.toml'
        end if
        if (trim(diag%kind) == 'test') then
            if (len_trim(diag%target) > 0) then
                diag%rerun = trim(rerun)//' '//trim(diag%target)
            end if
            if (is_timeout_text(diag%message)) then
                diag%hint = 'make this test faster or rename it *_slow'
            else if (index(diag%message, 'crashed:') > 0) then
                ! A 128+signal exit is a crash, not a slow test. Point at the
                ! usual causes and the tools that localize them.
                diag%hint = 'test crashed (memory bug or stack overflow): '// &
                    'rerun it alone, raise the stack (ulimit -s unlimited), '// &
                    'or rebuild with --flag "-fcheck=all -fbacktrace -g"'
            end if
        end if
    end subroutine diagnostic_from_log

    logical function names_compile_directory(line, directory) result(is_directory)
        character(len=*), intent(in) :: line
        character(len=*), intent(inout) :: directory

        is_directory = index(line, COMPILE_DIRECTORY_LINE) == 1
        if (is_directory) directory = line(len(COMPILE_DIRECTORY_LINE) + 1:)
    end function names_compile_directory

    pure function file_in_directory(file, directory) result(path)
        !! A diagnostic names its file as fo's caller can open it.
        character(len=*), intent(in) :: file, directory
        character(len=256) :: path

        path = file
        if (len_trim(directory) > 0 .and. file(1:1) /= '/') &
            path = trim(directory)//'/'//file
    end function file_in_directory

    subroutine parse_location_line(line, file, line_no, column, found)
        character(len=*), intent(in) :: line
        character(len=256), intent(out) :: file
        integer, intent(out) :: line_no, column
        logical, intent(out) :: found

        character(len=512) :: clean, number
        integer :: ext, colon1, colon2, iostat, n_file

        file = ''
        line_no = 0
        column = 0
        found = .false.

        clean = adjustl(line)
        ext = index(clean, '.f90:')
        if (ext == 0) ext = index(clean, '.F90:')
        if (ext == 0) return

        colon1 = ext + 4
        colon2 = index(clean(colon1 + 1:), ':')
        if (colon2 == 0) return
        colon2 = colon1 + colon2

        number = clean(colon1 + 1:colon2 - 1)
        read (number, *, iostat=iostat) line_no
        if (iostat /= 0) return

        number = clean(colon2 + 1:)
        if (index(number, ':') > 0) number = number(1:index(number, ':') - 1)
        read (number, *, iostat=iostat) column
        if (iostat /= 0) column = 0

        n_file = min(colon1 - 1, len(file))
        if (n_file <= 0) return
        file = ''
        file(1:n_file) = clean(1:n_file)
        found = .true.
    end subroutine parse_location_line

    subroutine consider_log_line(line, summary, fallback, best_priority, selected)
        character(len=*), intent(in) :: line
        character(len=*), intent(inout) :: summary, fallback
        integer, intent(inout) :: best_priority
        logical, intent(out) :: selected

        character(len=512) :: clean
        integer :: priority

        selected = .false.
        clean = adjustl(line)
        if (len_trim(clean) == 0) return
        if (trim(clean) == 'STOP 1') return
        if (index(clean, 'Backtrace') > 0) return
        ! fo's own wall-time record of a test run, never a cause.
        if (index(clean, 'TEST_WALL ') == 1) return

        fallback = clean
        priority = 0
        if (index(clean, 'fo: test target ') > 0 .and. &
            index(clean, ' returned exit code') > 0) then
            priority = 7
        else if (index(clean, 'ERROR STOP') > 0) then
            priority = 6
        else if (index(clean, 'Fatal Error:') > 0 .or. &
                index(clean, 'Cannot open file') > 0) then
            priority = 5
        else if (index(clean, 'undefined reference') > 0 .or. &
                index(clean, 'multiple definition of') > 0 .or. &
                index(clean, 'duplicate symbol') > 0 .or. &
                index(clean, 'ld: cannot find') > 0 .or. &
                index(clean, 'cannot find -l') > 0 .or. &
                index(clean, 'library not found') > 0) then
            priority = 5
        else if (index(clean, 'Error:') > 0 .or. &
                index(clean, 'error:') > 0) then
            priority = 4
        else if (index(clean, 'timeout') > 0 .or. &
                index(clean, 'Timeout') > 0) then
            priority = 4
        else if (index(clean, 'FAIL:') > 0) then
            priority = 3
        else if (index(clean, 'returned exit code') > 0) then
            priority = 2
        else if (index(clean, '<ERROR>') > 0 .or. &
                index(clean, 'FAIL') > 0) then
            priority = 1
        end if

        if (priority > 0 .and. priority >= best_priority) then
            summary = clean
            best_priority = priority
            selected = .true.
        end if
    end subroutine consider_log_line

    function default_hint(kind) result(hint)
        character(len=*), intent(in) :: kind
        character(len=256) :: hint

        select case (trim(kind))
        case ('build')
            hint = 'fix the first compiler diagnostic, then rerun fo build'
        case ('install')
            hint = 'fix the first install diagnostic, then rerun fo install'
        case ('test')
            hint = 'rerun the failing test alone and read its log'
        case default
            hint = 'rerun the reported fo command after fixing the input'
        end select
    end function default_hint

    subroutine ninja_failed_step(line, step)
        !! The output a failed Ninja edge was building, from
        !! `FAILED: [code=N] <outputs>`.
        character(len=*), intent(in) :: line
        character(len=*), intent(inout) :: step
        character(len=:), allocatable :: rest

        if (index(line, 'FAILED: ') /= 1) return
        rest = adjustl(line(9:))
        if (index(rest, '[code=') == 1 .and. index(rest, ']') > 0) &
            rest = adjustl(rest(index(rest, ']') + 1:))
        step = trim(rest)
    end subroutine ninja_failed_step

    function infer_target(summary) result(target)
        character(len=*), intent(in) :: summary
        character(len=128) :: target

        integer :: pos, start, finish

        target = ''
        pos = index(summary, 'test_')
        if (pos == 0) return

        start = pos
        finish = start
        do while (finish <= len_trim(summary))
            select case (summary(finish:finish))
            case (' ', ':', ';', ',', ')', '(', '"')
                exit
            case default
                finish = finish + 1
            end select
        end do
        target = summary(start:finish - 1)
    end function infer_target

    logical function is_timeout_text(text)
        character(len=*), intent(in) :: text

        is_timeout_text = index(text, 'timeout') > 0 .or. &
            index(text, 'Timeout') > 0 .or. &
            index(text, 'timed out') > 0
    end function is_timeout_text

    logical function is_linker_error(text)
        character(len=*), intent(in) :: text

        is_linker_error = index(text, 'undefined reference') > 0 .or. &
            index(text, 'ld: cannot find') > 0 .or. &
            index(text, 'cannot find -l') > 0 .or. &
            index(text, 'library not found') > 0
    end function is_linker_error

    logical function is_runner_crash(text)
        character(len=*), intent(in) :: text

        is_runner_crash = index(text, 'malloc') > 0 .or. &
            index(text, 'Assertion') > 0 .or. &
            index(text, 'SIGABRT') > 0 .or. &
            index(text, 'SIGSEGV') > 0 .or. &
            index(text, 'double free') > 0 .or. &
            index(text, 'corrupted') > 0
    end function is_runner_crash

end module fo_diagnostics
