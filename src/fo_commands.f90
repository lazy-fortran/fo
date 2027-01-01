module fo_commands
    !! The commands of fo.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use, intrinsic :: iso_fortran_env, only: input_unit, int64
    use fo_build, only: build_finish, build_leave, build_link_of, build_plan, build_prepare, build_run, build_t, OUT, request_t
    use fo_cases, only: case_t, cases_run, how_t
    use fo_check, only: choose_files, format_files, lint_files
    use fo_cmake, only: cmake_build, cmake_tests
    use fo_doc, only: doc_examples, doc_make
    use fo_fetch, only: cache_folder
    use fo_files, only: is_fortran
    use fo_project, only: IS_APP, IS_TEST
    use fo_push, only: hook_install, push_check
    use fo_store, only: store_drop, store_open
    use fo_test, only: tests_choose, tests_list, tests_reads
    use fo_text, only: base_name, environment, folder_of, joined, LINE, say, seconds, stem, stop_with, words
    use fo_update, only: pins_follow, pins_raise, pins_restore
    use fortstd_hash, only: sha256_string
    use fortstd_program, only: job_t, program_arguments, program_replace, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: str, string_list_t
    use fortstd_system, only: file_copy, file_exists, file_remove, file_write_all, folder_create, folder_exists, folder_open, &
        folder_remove_tree, folder_t, name_resolve, time_steady
    implicit none
    private
    public :: fo_main

    character(len=*), parameter :: VERSION = '1.0.0'
    character(len=*), parameter :: HELP(*) = [character(len=100) :: &
        'fo builds and tests Fortran projects with fpm.toml or CMakeLists.txt.', &
        'It does nothing twice: what is compiled or has passed is reused until something it reads changes.', &
        '', &
        '  fo build [NAME...]            compile the programs, or those named', &
        '  fo test [NAME...]             run the tests that have not passed yet. NAME may have *, or be NAME::CASE', &
        '  fo run NAME|FILE.f90 [ARG...] build a program or a single file and run it. Also: fo FILE.f90', &
        '  fo check                      build, tests, language and format', &
        '  fo lint [FILE...]             check the language', &
        '  fo fmt [FILE...]              format', &
        '  fo update                     newest commits of the dependencies, kept if the tests pass', &
        '  fo install [--prefix FOLDER]  release programs to ~/.local/bin', &
        '  fo doc                        run the examples and make the pages of the project with fdoc', &
        '  fo hook                       test every push of this repository before it leaves', &
        '  fo new NAME                   a new project', &
        '  fo clean [--cache]            remove the build, or also the results of all projects', &
        '', &
        '  --all                         tests named *_slow too', &
        '  --again                       also what has passed', &
        '  --list                        only show the names', &
        '  --json, --quiet', &
        '  --debug, --release, --asan    checks at run time, speed, or errors of memory', &
        '  --flag "FLAGS"                for the compiler', &
        '  --compiler NAME               default: FC, else gfortran. In CMake projects as CMake chooses', &
        '  --features A,B                of fpm.toml', &
        '  --with FOLDER                 a checkout in place of the dependency with its name', &
        '  --changed, --check            fmt and lint: files git calls changed. fmt: change nothing', &
        '  --locked                      do not raise commits', &
        '', &
        'FO_CACHE_DIR, FO_CACHE_SIZE (GiB, 5) and FO_CMAKE_ARGS are the settings. build/fo/bin has the programs.']

    interface
        integer(c_int) function c_chdir(path) bind(C, name='chdir')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
        end function c_chdir
    end interface

    type(string_list_t), save :: arguments, names, rest
    type(request_t), save :: request
    type(how_t), save :: how
    character(len=:), allocatable, save :: command, prefix, start, root, old_pins
    logical, save :: with_slow, only_list, changed_only, checks_only, is_locked, with_cache, is_cmake
    integer(int64), save :: began

contains

    subroutine fo_main()
        began = time_steady()
        call program_arguments(arguments)
        call read_arguments()
        select case (command)
        case ('help')
            call show_help()
        case ('version')
            call say('fo ' // VERSION)
        case ('new')
            call make_project()
        case ('hook')
            call hook_install()
        case ('push')
            call push_check(all_input())
        case ('build')
            call enter_project()
            call do_build()
        case ('test')
            call enter_project()
            call do_test()
        case ('run')
            call do_run()
        case ('check')
            call enter_project()
            call do_check()
        case ('lint', 'fmt')
            call enter_project()
            call do_files()
        case ('update')
            call enter_project()
            call do_update()
        case ('install')
            call enter_project()
            call do_install()
        case ('doc')
            call enter_project()
            call do_doc()
        case ('clean')
            call enter_project(optional=with_cache)
            call do_clean()
        case default
            call stop_with('no command "' // command // '". See fo help')
        end select
    end subroutine fo_main

    subroutine read_arguments()
        integer :: k, equals
        character(len=:), allocatable :: a, value
        command = 'help'
        request%profile = ''
        request%compiler = ''
        prefix = environment('HOME') // '/.local'
        with_slow = .false.
        only_list = .false.
        changed_only = .false.
        checks_only = .false.
        is_locked = .false.
        with_cache = .false.
        if (arguments%n == 0) return
        command = arguments%items(1)%s
        k = 2
        if (is_fortran(command) .and. file_exists(command)) then
            command = 'run'
            k = 1
        end if
        if (command == '-h' .or. command == '--help') command = 'help'
        if (command == '--version') command = 'version'
        if (command == 'exec') command = 'run'          ! the headers of generated files say exec
        if (command == 'push') return
        do while (k <= arguments%n)
            a = arguments%items(k)%s
            k = k + 1
            if (a == '--') cycle
            if (a(1:min(1, len(a))) /= '-') then
                call names%push(a)
                if (command /= 'run') cycle
                do while (k <= arguments%n)             ! the rest belongs to the program
                    if (.not. (rest%n == 0 .and. arguments%items(k)%s == '--')) call rest%push(arguments%items(k)%s)
                    k = k + 1
                end do
                exit
            end if
            value = ''
            equals = index(a, '=')
            if (equals > 0) then
                value = a(equals + 1:)
                a = a(:equals - 1)
            end if
            select case (a)
            case ('--all')
                with_slow = .true.
            case ('--again', '--rerun')
                how%again = .true.
            case ('--list')
                only_list = .true.
            case ('--json')
                how%is_json = .true.
                request%is_quiet = .true.
            case ('--quiet', '-q')
                how%is_quiet = .true.
                request%is_quiet = .true.
            case ('--debug', '--release', '--asan')
                request%profile = a(3:)
            case ('--profile')
                call need_value()
                if (.not. any(value == ['debug  ', 'release', 'asan   '])) call request%features%push(value)
                if (any(value == ['debug  ', 'release', 'asan   '])) request%profile = value
            case ('--flag')
                call need_value()
                call words(value, request%flags)
            case ('--compiler')
                call need_value()
                request%compiler = value
            case ('--features')
                call need_value()
                do equals = 1, len(value)
                    if (value(equals:equals) == ',') value(equals:equals) = ' '
                end do
                call words(value, request%features)
            case ('--with')
                call need_value()
                call request%locals%push(whole_path(value))
            case ('--prefix')
                call need_value()
                prefix = whole_path(value)
            case ('--changed')
                changed_only = .true.
            case ('--check')
                checks_only = .true.
            case ('--locked')
                is_locked = .true.
            case ('--cache')
                with_cache = .true.
            case ('--help', '-h')
                command = 'help'
                return
            case ('--since', '--only-changed', '--affected')
                call stop_with(a // ' is gone. `fo test` runs only what has not passed.')
            case default
                call stop_with('no option ' // a // '. See fo help')
            end select
        end do

    contains

        subroutine need_value()
            if (equals > 0) return
            if (k > arguments%n) call stop_with(a // ' needs a value')
            value = arguments%items(k)%s
            k = k + 1
        end subroutine need_value

    end subroutine read_arguments

    function whole_path(path) result(whole)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: whole
        type(status_t) :: status
        call name_resolve(path, whole, status)
        if (status%ok()) return
        call name_resolve('.', whole, status)
        whole = joined(whole, path)
    end function whole_path

    subroutine show_help()
        integer :: k
        do k = 1, size(HELP)
            call say(trim(HELP(k)))
        end do
    end subroutine show_help

    function all_input() result(text)
        character(len=:), allocatable :: text
        character(len=2000) :: one
        integer :: status
        text = ''
        do
            read (input_unit, '(a)', iostat=status) one
            if (status /= 0) exit
            text = text // trim(one) // LINE
        end do
    end function all_input

    subroutine enter_project(optional)
        !! The next folder upwards with a project.
        logical, intent(in), optional :: optional
        integer :: slash
        start = whole_path('.')
        root = start
        do
            if (file_exists(root // '/fpm.toml')) exit
            if (file_exists(root // '/CMakeLists.txt')) then
                call outermost()
                exit
            end if
            slash = index(root, '/', back=.true.)
            if (slash <= 1) then
                if (present(optional)) then
                    if (optional) return
                end if
                call stop_with('no fpm.toml or CMakeLists.txt here or above')
            end if
            root = root(:slash - 1)
        end do
        if (c_chdir(root // c_null_char) /= 0) call stop_with('cannot enter ' // root)
        is_cmake = .not. file_exists('fpm.toml')
    end subroutine enter_project

    subroutine outermost()
        !! A folder of a CMake project has a CMakeLists.txt too.
        character(len=:), allocatable :: above
        above = root
        do
            above = above(:max(0, index(above, '/', back=.true.) - 1))
            if (.not. file_exists(above // '/CMakeLists.txt') .or. len(above) == 0) return
            root = above
        end do
    end subroutine outermost

    subroutine follow_pins()
        !! Only for a project that wants it, see `pins_follow`.
        character(len=:), allocatable :: text
        type(status_t) :: status
        old_pins = ''
        if (is_locked) return
        call read_text('fpm.toml', text, status)
        if (index(text, 'raise-pins = true') == 0) return
        call pins_follow(old_pins)
    end subroutine follow_pins

    subroutine read_text(path, text, status)
        use fortstd_system, only: file_read_all
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        call file_read_all(path, text, status)
        if (.not. status%ok()) text = ''
    end subroutine read_text

    subroutine make(b)
        !! Prepares, plans and runs. New commits of dependencies that do not
        !! build are taken back.
        type(build_t), intent(inout) :: b
        call follow_pins()
        call start_build(b)
        if (.not. b%has_failed .or. len(old_pins) == 0) return
        call say('fo: the new commits do not build. Back to the old ones.')
        call pins_restore(old_pins)
        call build_finish(b)
        call build_leave(b)
        call renew(b)
        call start_build(b)
    end subroutine make

    subroutine renew(b)
        type(build_t), intent(out) :: b
        if (b%is_locked) return
    end subroutine renew

    subroutine start_build(b)
        type(build_t), intent(inout) :: b
        type(string_list_t) :: unknown
        integer :: k, i
        call build_prepare(b, request)
        b%request%only = string_list_t()
        if (request%tests) then
            call tests_choose(b, names, with_slow, b%request%only, unknown)
            if (unknown%n > 0) call stop_with('no test ' // unknown%items(1)%s // '. See fo test --list')
        else
            do i = 1, names%n
                do k = 1, size(b%targets)
                    if (b%targets(k)%name == names%items(i)%s) exit
                end do
                if (k > size(b%targets)) call stop_with('no program ' // names%items(i)%s // '. See fo build --list')
                call b%request%only%push(names%items(i)%s)
            end do
        end if
        if (only_list .and. .not. request%tests) return
        call build_plan(b)
        call build_run(b)
    end subroutine start_build

    subroutine do_build()
        type(build_t) :: b
        logical :: ok
        integer :: k
        if (is_cmake) then
            call cmake_build(request%profile, request%compiler, request%flags, names, .false., ok)
            if (.not. ok) stop 1, quiet = .true.
            return
        end if
        request%tests = .false.
        call make(b)
        if (only_list) then
            do k = 1, size(b%targets)
                if (b%targets(k)%kind /= IS_TEST) call say(b%targets(k)%name)
            end do
            call build_leave(b)
            return
        end if
        call build_finish(b)
        if (.not. b%has_failed .and. names%n == 0 .and. request%profile == 'release') call do_last_step(b)
        call build_leave(b)
        call tell_build(b, .true.)
        if (b%has_failed) stop 1, quiet = .true.
    end subroutine do_build

    subroutine do_last_step(b)
        !! A program of the project that makes something of what was built, so
        !! that nobody goes on using what it made before.
        type(build_t), intent(inout) :: b
        character(len=*), parameter :: MARK = 'build/fo/last-step'
        character(len=:), allocatable :: files, programs, before
        character(len=64) :: key
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        integer :: k
        associate (name => b%packages(1)%last_step)
            if (len(name) == 0) return
            do k = 1, size(b%targets)
                if (b%targets(k)%kind == IS_APP .and. b%targets(k)%name == name) exit
            end do
            if (k > size(b%targets)) call stop_with('last-step: no program ' // name)
            call tests_reads(b, files, programs)
            key = sha256_string('last 1' // LINE // name // LINE // files // LINE // programs)
            if (file_exists(MARK)) then
                call read_text(MARK, before, status)
                if (status%ok() .and. before == key) return
                call file_remove(MARK, status)
            end if
            job%program = whole_path(b%actions(build_link_of(b, k))%output)
            call program_run(job, result, status)
            if (.not. status%ok()) call stop_with(status%message)
            if (result%exit_code /= 0) call stop_with('last-step: ' // name // ' failed', 1)
            call file_write_all(MARK, key, status)
        end associate
    end subroutine do_last_step

    subroutine tell_build(b, always)
        type(build_t), intent(in) :: b
        logical, intent(in) :: always
        character(len=:), allocatable :: text
        if (how%is_json) return
        if (b%has_failed) then
            call say('build FAILED: ' // str(b%n_failed) // ' of ' // str(b%n_actions) // ' steps')
            return
        end if
        if (.not. always .or. how%is_quiet) return
        text = 'built (' // str(b%n_run) // ' steps run'
        if (b%n_reused > 0) text = text // ', ' // str(b%n_reused) // ' from the store'
        call say(text // ', ' // str(b%n_actions - b%n_run - b%n_reused) // ' unchanged, ' // &
            seconds(time_steady() - began) // ')')
    end subroutine tell_build

    subroutine do_doc()
        type(build_t) :: b
        type(string_list_t) :: programs
        logical :: ok
        integer :: k
        call doc_examples(names)
        if (is_cmake) then
            call cmake_build(request%profile, request%compiler, request%flags, names, .true., ok)
            if (.not. ok) stop 1, quiet = .true.
            do k = 1, names%n
                call programs%push('build/' // names%items(k)%s)
            end do
        else if (names%n > 0) then
            request%is_quiet = .true.
            call make(b)
            call build_finish(b)
            call build_leave(b)
            call tell_build(b, .false.)
            if (b%has_failed) stop 1, quiet = .true.
            do k = 1, size(b%targets)
                if (b%targets(k)%kind == IS_TEST .or. .not. names%has(b%targets(k)%name)) cycle
                call programs%push(b%actions(build_link_of(b, k))%output)
            end do
        end if
        call doc_make(programs)
    end subroutine do_doc

    subroutine do_test()
        logical :: ok
        call test_all(ok)
        if (.not. ok) stop 1, quiet = .true.
    end subroutine do_test

    subroutine test_all(ok)
        logical, intent(out) :: ok
        type(build_t) :: b
        type(case_t), allocatable :: cases(:)
        type(string_list_t) :: none
        integer :: k, n_failed
        if (is_cmake) then
            call cmake_build(request%profile, request%compiler, request%flags, none, .true., ok)
            if (.not. ok) return
            call store_open()
            call cmake_tests(names, with_slow, cases)
        else
            request%tests = .true.
            request%examples = .false.
            call make(b)
            if (b%has_failed) call tell_build(b, .false.)
            if (b%has_failed .and. how%is_json) call say('{"ok":false,"build":"failed"}')
            call tests_list(b, b%request%only, names, cases)
            call build_finish(b)
            if (b%has_failed .and. how%is_json) then
                ok = .false.
                return
            end if
        end if
        if (names%n > 0 .and. size(cases) == 0 .and. .not. b%has_failed) call stop_with('no test ' // names%join(' '))
        if (only_list) then
            do k = 1, size(cases)
                call say(cases(k)%name)
            end do
            ok = is_cmake .or. .not. b%has_failed
        else
            call cases_run(cases, how, n_failed)
            ok = n_failed == 0
            if (.not. is_cmake) ok = ok .and. .not. b%has_failed
            if (n_failed > 0 .and. allocated(old_pins)) then
                if (len(old_pins) > 0) call say('fo: the commits of dependencies are new. git checkout fpm.toml takes them back.')
            end if
        end if
        if (.not. is_cmake) call build_leave(b)
    end subroutine test_all

    subroutine do_run()
        type(build_t) :: b
        type(job_t) :: job
        type(status_t) :: status
        character(len=:), allocatable :: file, text, folder
        character(len=64) :: hex
        type(folder_t) :: here
        logical :: is_file
        integer :: k, slash
        if (names%n == 0) call stop_with('which program? See fo build --list')
        start = whole_path('.')
        call folder_open(here, start, status)
        is_file = is_fortran(names%items(1)%s) .and. file_exists(names%items(1)%s)
        if (is_file) then
            ! a small project in the store of the user, or the one that the file is in
            file = whole_path(names%items(1)%s)
            folder = folder_of(file)
            request%beside = folder(:len(folder) - 1)
            hex = sha256_string(file)
            folder = cache_folder() // '/run/' // stem(file) // '-' // hex(:12)
            call folder_create(folder, status, parents=.true.)
            text = 'name = "run"' // LINE // '[library]' // LINE // 'source-dir = "none"' // LINE
            root = request%beside
            do
                if (file_exists(root // '/fpm.toml')) then
                    call read_project_name(root, file)
                    text = text // '[dependencies]' // LINE // file // ' = { path = "' // root // '" }' // LINE
                    exit
                end if
                slash = index(root, '/', back=.true.)
                if (slash <= 1) exit
                root = root(:slash - 1)
            end do
            text = text // '[[executable]]' // LINE // 'name = "run"' // LINE // 'source-dir = "/"' // LINE // &
                'main = "' // whole_path(names%items(1)%s) // '"' // LINE
            call file_write_all(folder // '/fpm.toml', text, status)
            if (c_chdir(folder // c_null_char) /= 0) call stop_with('cannot enter ' // folder)
            names%items(1)%s = 'run'
            is_cmake = .false.
        else
            call enter_project()
            if (is_cmake) call stop_with('fo run works with fpm.toml')
        end if
        request%tests = .false.
        request%is_quiet = .true.
        call make(b)
        call build_finish(b)
        if (b%has_failed) then
            call tell_build(b, .false.)
            stop 1, quiet = .true.
        end if
        do k = 1, size(b%targets)
            if (b%targets(k)%name == names%items(1)%s .and. build_link_of(b, k) > 0) exit
        end do
        job%program = whole_path(b%actions(build_link_of(b, k))%output)
        call build_leave(b)
        job%arguments = rest
        job%folder = here
        call program_replace(job, status)
        call stop_with(status%message)
    end subroutine do_run

    subroutine read_project_name(folder, name)
        use fo_toml, only: toml_read, toml_t
        character(len=*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: name
        character(len=:), allocatable :: text, error
        type(toml_t) :: t
        type(status_t) :: status
        call read_text(folder // '/fpm.toml', text, status)
        call toml_read(text, t, error)
        name = base_name(folder)
        call t%text(1, 'name', name)
    end subroutine read_project_name

    subroutine do_files()
        type(string_list_t) :: files
        logical :: ok
        integer :: k
        do k = 1, names%n
            names%items(k)%s = joined(start, names%items(k)%s)
            if (index(names%items(k)%s, root // '/') == 1) names%items(k)%s = names%items(k)%s(len(root) + 2:)
        end do
        call choose_files(names, changed_only, files)
        if (command == 'fmt') then
            call format_files(files, checks_only, ok)
        else
            call lint(files, ok)
        end if
        if (.not. ok) stop 1, quiet = .true.
    end subroutine do_files

    subroutine lint(files, ok)
        type(string_list_t), intent(in) :: files
        logical, intent(out) :: ok
        type(build_t) :: b
        if (is_cmake) call stop_with('fo lint works with fpm.toml')
        request%tests = .true.
        call build_prepare(b, request)
        call build_finish(b)
        call build_leave(b)
        call lint_files(b, files, ok)
    end subroutine lint

    subroutine do_check()
        type(string_list_t) :: files, none
        logical :: ok(3)
        call test_all(ok(1))
        call choose_files(none, changed_only, files)
        ok(2) = .true.
        if (.not. is_cmake) call lint(files, ok(2))
        call format_files(files, .true., ok(3))
        if (.not. all(ok)) stop 1, quiet = .true.
    end subroutine do_check

    subroutine do_update()
        logical :: ok
        if (is_cmake) call stop_with('fo update works with fpm.toml')
        call pins_raise(.false., old_pins)
        if (len(old_pins) == 0) then
            call say('all commits are the newest')
            return
        end if
        is_locked = .true.
        call test_all(ok)
        if (ok) return
        call pins_restore(old_pins)
        call say('fpm.toml is as before')
        stop 1, quiet = .true.
    end subroutine do_update

    subroutine do_install()
        type(build_t) :: b
        type(status_t) :: status
        character(len=:), allocatable :: to
        integer :: k
        if (is_cmake) call stop_with('cmake --install build')
        request%examples = .false.
        if (len(request%profile) == 0) request%profile = 'release'
        call make(b)
        call build_finish(b)
        if (b%has_failed) then
            call tell_build(b, .false.)
            stop 1, quiet = .true.
        end if
        call folder_create(prefix // '/bin', status, parents=.true.)
        do k = 1, size(b%targets)
            if (b%targets(k)%kind /= IS_APP .or. build_link_of(b, k) == 0) cycle
            to = prefix // '/bin/' // b%targets(k)%name
            call file_copy(b%actions(build_link_of(b, k))%output, to, status, permissions=int(o'755'))
            if (.not. status%ok()) call stop_with(status%message)
            call say(to)
        end do
        call build_leave(b)
    end subroutine do_install

    subroutine do_clean()
        type(status_t) :: status
        if (len(root) > 0) call folder_remove_tree('build/fo', status)
        if (.not. with_cache) return
        call store_open()
        call store_drop(-1_int64)
        call folder_remove_tree(cache_folder() // '/run', status)
        call folder_remove_tree(cache_folder() // '/push', status)
    end subroutine do_clean

    subroutine make_project()
        character(len=:), allocatable :: name
        type(status_t) :: status
        if (names%n /= 1) call stop_with('fo new NAME')
        name = names%items(1)%s
        if (folder_exists(name)) call stop_with(name // ' exists')
        call folder_create(name // '/src', status, parents=.true.)
        if (.not. status%ok()) call stop_with(status%message)
        call folder_create(name // '/app', status)
        call folder_create(name // '/test', status)
        call put('fpm.toml', 'name = "' // name // '"' // LINE // 'version = "0.1.0"' // LINE)
        call put('.gitignore', '/build/' // LINE)
        call put('src/' // name // '.f90', 'module ' // name // LINE // '    implicit none' // LINE // '    private' // LINE // &
            '    public :: twice' // LINE // LINE // 'contains' // LINE // LINE // &
            '    pure integer function twice(n)' // LINE // '        integer, intent(in) :: n' // LINE // LINE // &
            '        twice = 2*n' // LINE // '    end function twice' // LINE // LINE // 'end module ' // name // LINE)
        call put('app/main.f90', 'program main' // LINE // '    use ' // name // ', only: twice' // LINE // &
            '    implicit none' // LINE // LINE // '    print ''(i0)'', twice(21)' // LINE // 'end program main' // LINE)
        call put('test/test_twice.f90', 'program test_twice' // LINE // '    use ' // name // ', only: twice' // LINE // &
            '    implicit none' // LINE // LINE // '    if (twice(3) /= 6) error stop ''twice(3) is not 6''' // LINE // &
            'end program test_twice' // LINE)
    contains
        subroutine put(path, text)
            character(len=*), intent(in) :: path, text
            call file_write_all(name // '/' // path, text, status)
            if (.not. status%ok()) call stop_with(status%message)
        end subroutine put
    end subroutine make_project

end module fo_commands
