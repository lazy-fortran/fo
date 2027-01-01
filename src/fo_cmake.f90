module fo_cmake
    !! Projects with CMakeLists.txt: cmake builds, ctest runs each test, and fo
    !! keeps what passed.
    use fo_build, only: OUT
    use fo_cases, only: case_t
    use fo_files, only: files_hash, files_t, is_source, list_tree
    use fo_text, only: environment, LINE, matches, stop_with, words
    use fortstd_hash, only: sha256_string
    use fortstd_json_parse, only: JSON_ARRAY_END, JSON_ARRAY_START, JSON_BOOL, JSON_END_OF_INPUT, JSON_ERROR, json_event_t, &
        JSON_INTEGER, JSON_KEY, JSON_OBJECT_END, JSON_OBJECT_START, json_parser_init, json_parser_next, json_parser_t, JSON_STRING
    use fortstd_program, only: job_t, program_result_t, program_run, STREAM_SAME, stream_t
    use fortstd_status, only: status_t
    use fortstd_string, only: ends_with, str, string_list_t
    use fortstd_system, only: file_exists, file_info, file_info_t, file_read_all, file_write_all, folder_create, name_resolve, &
        program_find, system_cores
    implicit none
    private
    character(len=*), parameter :: STATE = OUT // 'state-cmake'

    public :: cmake_build, cmake_tests

contains

    subroutine cmake_build(profile, compiler, flags, only, is_quiet, ok)
        !! Flags that begin with -D go to cmake, the others to the Fortran compiler.
        !! Without a `compiler` the build folder keeps its own, a new one takes that of the project or FC.
        character(len=*), intent(in) :: profile, compiler
        type(string_list_t), intent(in) :: flags, only
        logical, intent(in) :: is_quiet
        logical, intent(out) :: ok
        type(string_list_t) :: a, fortran
        character(len=:), allocatable :: path, text, before
        type(status_t) :: status
        integer :: k
        call folder_create(OUT, status, parents=.true.)
        call a%push('-S')
        call a%push('.')
        call a%push('-B')
        call a%push('build')
        if (.not. file_exists('build/CMakeCache.txt')) then
            call program_find('ninja', path, status)
            if (status%ok()) then
                call a%push('-G')
                call a%push('Ninja')
            end if
        end if
        select case (profile)
        case ('debug', 'asan')
            call a%push('-DCMAKE_BUILD_TYPE=Debug')
        case ('release')
            call a%push('-DCMAKE_BUILD_TYPE=Release')
        end select
        if (len(compiler) > 0) then
            call program_find(compiler, path, status)
            if (.not. status%ok()) call stop_with('no compiler ' // compiler)
            if (path(1:1) /= '/') then                       ! cmake would look for it in the build folder
                call name_resolve('.', text, status)
                if (.not. status%ok()) call stop_with(status%message)
                path = text // '/' // path
            end if
            call a%push('-DCMAKE_Fortran_COMPILER=' // path)
        end if
        do k = 1, flags%n
            if (flags%items(k)%s(:min(2, len(flags%items(k)%s))) == '-D' .and. index(flags%items(k)%s, '=') > 0) then
                call a%push(flags%items(k)%s)
            else
                call fortran%push(flags%items(k)%s)
            end if
        end do
        if (fortran%n > 0) call a%push('-DCMAKE_Fortran_FLAGS=' // fortran%join(' '))
        call words(environment('FO_CMAKE_ARGS'), a)
        call program_find('fortcache', path, status)
        if (status%ok()) call a%push('-DCMAKE_Fortran_COMPILER_LAUNCHER=' // path)
        ! cmake itself notices changed files, so only new settings need this step
        text = a%join(LINE)
        call file_read_all(OUT // 'cmake', before, status)
        ok = .true.
        if (.not. status%ok()) before = ''
        if (before /= text .or. .not. file_exists('build/CMakeCache.txt')) then
            call run('cmake', a, is_quiet, ok)
            if (.not. ok) return
            call file_write_all(OUT // 'cmake', text, status)
        end if
        a = string_list_t()
        call a%push('--build')
        call a%push('build')
        call a%push('--parallel')
        call a%push(str(system_cores()))
        if (only%n > 0) call a%push('--target')
        do k = 1, only%n
            call a%push(only%items(k)%s)
        end do
        call run('cmake', a, is_quiet, ok)
    end subroutine cmake_build

    subroutine run(program, arguments, is_quiet, ok)
        character(len=*), intent(in) :: program
        type(string_list_t), intent(in) :: arguments
        logical, intent(in) :: is_quiet
        logical, intent(out) :: ok
        character(len=:), allocatable :: output, error
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        job%program = program
        job%arguments = arguments
        if (is_quiet) then
            call program_run(job, result, status, output=output, error=error)
        else
            job%output = stream_t(STREAM_SAME)
            call program_run(job, result, status)
        end if
        if (.not. status%ok()) call stop_with(status%message)
        ok = result%exit_code == 0
        if (is_quiet .and. .not. ok) write (*, '(a)') output // error
    end subroutine run

    subroutine cmake_tests(patterns, with_slow, cases)
        !! A test counts as slow by its name or the label "slow".
        type(string_list_t), intent(in) :: patterns
        logical, intent(in) :: with_slow
        type(case_t), allocatable, intent(out) :: cases(:)
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        type(files_t) :: files
        type(case_t) :: one
        type(string_list_t) :: used
        character(len=:), allocatable :: text, inputs, name, key, label, property
        integer :: depth, number, cores
        logical :: in_tests, in_command, is_slow
        job%program = 'ctest'
        call words('--test-dir build --show-only=json-v1', job%arguments)
        call program_run(job, result, status, output=text)
        if (.not. status%ok()) call stop_with(status%message)
        allocate (cases(0))
        if (result%exit_code /= 0) call stop_with('ctest cannot list the tests')
        call open_files(files)
        call hash_project(files, inputs)
        call json_parser_init(parser, text)
        depth = 0
        number = 0
        in_tests = .false.
        in_command = .false.
        key = ''
        do
            call json_parser_next(parser, event)
            select case (event%event_type)
            case (JSON_END_OF_INPUT, JSON_ERROR)
                exit
            case (JSON_OBJECT_START, JSON_ARRAY_START)
                depth = depth + 1
                if (depth == 2 .and. key == 'tests') in_tests = .true.
                if (in_tests .and. depth == 3 .and. event%event_type == JSON_OBJECT_START) then
                    name = ''
                    label = ''
                    property = ''
                    cores = 1
                    used = string_list_t()
                end if
                if (in_tests .and. depth == 4 .and. key == 'command') in_command = .true.
            case (JSON_OBJECT_END, JSON_ARRAY_END)
                if (in_tests .and. depth == 3 .and. event%event_type == JSON_OBJECT_END) then
                    number = number + 1
                    call take()
                end if
                if (depth == 4) in_command = .false.
                if (depth == 2) in_tests = .false.
                depth = depth - 1
            case (JSON_KEY)
                key = event%string_val
            case (JSON_STRING)
                if (.not. in_tests) cycle
                if (in_command) call used%push(event%string_val)
                if (depth == 3 .and. key == 'name') name = event%string_val
                if (depth == 5 .and. key == 'name') property = event%string_val
                if (depth > 5 .and. event%string_val == 'slow') label = 'slow'
            case (JSON_INTEGER)
                if (in_tests .and. depth == 5 .and. property == 'PROCESSORS') cores = event%int_val
            case (JSON_BOOL)
                if (in_tests .and. depth == 5 .and. property == 'RUN_SERIAL' .and. event%bool_val) cores = huge(cores)
            end select
        end do
        call close_files(files)

    contains

        subroutine take()
            character(len=:), allocatable :: own
            character(len=64) :: hex
            integer :: k, i
            is_slow = label == 'slow' .or. ends_with(name, '_slow')
            if (patterns%n > 0) then
                do k = 1, patterns%n
                    if (matches(name, patterns%items(k)%s)) exit
                end do
                if (k > patterns%n) return
            else if (is_slow .and. .not. with_slow) then
                return
            end if
            one = case_t()
            one%name = name
            one%cores = cores
            one%job%program = 'ctest'
            call words('--test-dir build --output-on-failure -I ' // str(number) // ',' // str(number), one%job%arguments)
            one%limit = merge(7200, 1800, is_slow)      ! ctest has the limits of the project
            own = ''
            do i = 1, used%n
                if (.not. file_exists(used%items(i)%s)) cycle
                call files%look(used%items(i)%s, k)
                call files_hash(files, [k])
                own = own // files%at(k)%hash
            end do
            hex = sha256_string('ctest 1' // name // LINE // used%join(LINE) // LINE // own // LINE // inputs)
            one%key = hex
            cases = [cases, one]
        end subroutine take

    end subroutine cmake_tests

    subroutine hash_project(files, text)
        !! Everything but the sources that are compiled, and the shared
        !! libraries that were built.
        type(files_t), intent(inout) :: files
        character(len=:), allocatable, intent(out) :: text
        type(string_list_t) :: found, built
        integer, allocatable :: which(:)
        integer :: k, n
        call list_tree('', found)
        call list_tree('build', built)
        do k = 1, built%n
            if (ends_with(built%items(k)%s, '.so') .or. ends_with(built%items(k)%s, '.dylib')) call found%push(built%items(k)%s)
        end do
        call found%sort()
        allocate (which(found%n))
        n = 0
        do k = 1, found%n
            associate (path => found%items(k)%s)
                if (index(path, 'test') == 0) then
                    if (is_source(path) .or. ends_with(path, '.md')) cycle
                end if
                n = n + 1
                call files%look(path, which(n))
            end associate
        end do
        call files_hash(files, which(:n))
        text = ''
        do k = 1, n
            text = text // files%at(which(k))%path // ' ' // files%at(which(k))%hash // LINE
        end do
    end subroutine hash_project

    subroutine open_files(files)
        type(files_t), intent(inout) :: files
        character(len=:), allocatable :: text
        type(file_info_t) :: info
        type(status_t) :: status
        call file_read_all(STATE, text, status)
        if (.not. status%ok()) return
        call file_info(STATE, info, status)
        files%saved = info%modified
        call files%read(text)
    end subroutine open_files

    subroutine close_files(files)
        type(files_t), intent(in) :: files
        character(len=:), allocatable :: text
        type(status_t) :: status
        call files%write(text)
        call file_write_all(STATE, text, status)
    end subroutine close_files

end module fo_cmake
