program test_fo
    !! Each case makes a project in an empty folder, changes one thing and looks
    !! at what fo does. The store is in the folder too.
    use fo_text, only: environment, LINE, say
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_system, only: file_exists, file_remove, file_write_all, folder_create, folder_create_temporary, &
        folder_open, folder_remove_tree, name_resolve
    implicit none
    character(len=*), parameter :: CASES(*) = [character(len=16) :: 'nothing', 'comment', 'body', 'constant', &
        'module_gone', 'include', 'submodule', 'data', 'declared_input', 'helper', 'arguments', 'failure', 'second_folder', &
        'test_cases', 'timeout', 'skipped', 'slow', 'loose_files', 'circle', 'macro', 'one_file', 'uncommitted', 'dependency', &
        'own_module', 'interrupted', 'same_name', 'cmake', 'cmake_compiler', &
        'cmake_cores', 'wrong_name', 'last_step']
    character(len=:), allocatable :: fo, top, here, output, chosen
    type(status_t) :: status
    integer :: k, code, n_wrong

    if (environment('FO_TEST_LIST') == '1') then
        do k = 1, size(CASES)
            call say('fo-case ' // trim(CASES(k)))
        end do
        stop
    end if
    fo = environment('FO_PROGRAM')
    if (len(fo) == 0) fo = 'build/fo/bin/fo'
    call name_resolve(fo, output, status)
    if (.not. status%ok()) error stop 'FO_PROGRAM must name the fo to test'
    fo = output
    n_wrong = 0
    chosen = environment('FO_TEST_CASE')
    do k = 1, size(CASES)
        if (len(chosen) > 0 .and. CASES(k) /= chosen) cycle
        call folder_create_temporary('fo-test-', top, status)
        if (.not. status%ok()) error stop 'no temporary folder'
        here = top // '/one'
        call project()
        call run_case(trim(CASES(k)))
        call folder_remove_tree(top, status)
    end do
    if (n_wrong > 0) error stop 1

contains

    function with_type(component) result(text)
        character(len=*), intent(in) :: component
        character(len=:), allocatable :: text
        text = 'module a' // LINE // 'type :: t' // LINE // 'integer :: ' // component // LINE // 'integer :: y' // LINE // &
            'end type' // LINE // 'end module' // LINE
    end function with_type

    subroutine run_case(name)
        character(len=*), intent(in) :: name
        select case (name)
        case ('nothing')
            call has('test', 0, '2 tests passed (2 run')
            call has('test', 0, '2 tests passed (0 run')
            call has('build', 0, 'built (0 steps run')
        case ('comment')
            call has('test', 0, '2 tests passed')
            call write('src/a.f90', a('1', '10') // '! new' // LINE)
            call has('test', 0, '2 tests passed (0 run')
        case ('body')
            ! only `a` and the program: `b` knows nothing of the inside of `a`
            call has('build', 0, 'built (')
            call write('src/a.f90', a('2', '10'))
            call has('build', 0, 'built (2 steps run')
            call has('run p', 0, 'value 12')
            call has('test', 1, 'FAIL t_a')
        case ('constant')
            call has('run p', 0, 'value 11')
            call write('src/a.f90', a('1', '20'))
            call has('run p', 0, 'value 21')
        case ('module_gone')
            call has('build', 0, 'built (')
            call file_remove(here // '/src/a.f90', status)
            call has('build', 1, 'a.mod')
        case ('own_module')
            ! a file that reads the module that it holds itself must not find the one of the last build
            call write('src/b.f90', 'module b' // LINE // 'use a' // LINE // 'type(t), save :: v' // LINE // 'end module' // &
                LINE // &
                'subroutine s' // LINE // 'use b, only: v' // LINE // 'use a, only: t' // LINE // 'type(t) :: w' // LINE // &
                'w = v' // LINE // 'end subroutine' // LINE)
            call write('src/a.f90', with_type('x'))
            call file_remove(here // '/app/main.f90', status)
            call file_remove(here // '/test/t_a.f90', status)
            call file_remove(here // '/test/t_b.f90', status)
            call has('build', 0, 'built (')
            call write('src/a.f90', with_type('z'))
            call has('build', 0, 'built (2 steps run')
        case ('last_step')
            call write('fpm.toml', 'name = "p"' // LINE // '[extra.fo]' // LINE // 'last-step = "p"' // LINE)
            call has('build --release', 0, 'value 11')
            call hides('build --release', 'value')
            call hides('build', 'value')
            call write('src/a.f90', a('1', '20'))
            call has('build --release', 0, 'value 21')
            call write('data/wanted.txt', '12' // LINE)
            call has('build --release', 0, 'value 21')
            call write('fpm.toml', 'name = "p"' // LINE // '[extra.fo]' // LINE // 'last-step = "q"' // LINE)
            call has('build --release', 2, 'no program q')
        case ('include')
            call write('src/a.f90', 'module a' // LINE // 'include "n.inc"' // LINE // &
                'contains' // LINE // 'integer function f()' // LINE // 'f = 1' // LINE // 'end function' // LINE // &
                'end module' // LINE)
            call write('src/n.inc', 'integer, parameter :: N = 30' // LINE)
            call has('run p', 0, 'value 31')
            call write('src/n.inc', 'integer, parameter :: N = 40' // LINE)
            call has('run p', 0, 'value 41')
        case ('submodule')
            call write('src/a.f90', 'module a' // LINE // 'integer, parameter :: N = 10' // LINE // 'interface' // LINE // &
                'module integer function f()' // LINE // 'end function' // LINE // 'end interface' // LINE // 'end module' // LINE)
            call write('src/a_inside.f90', inside('3'))
            call has('run p', 0, 'value 13')
            call write('src/a_inside.f90', inside('4'))
            call has('run p', 0, 'value 14')
        case ('data')
            call has('test', 0, '2 tests passed')
            call write('data/wanted.txt', '12' // LINE)
            call has('test', 1, 'FAIL t_b')
        case ('declared_input')
            ! only what is declared counts, also while it is not there
            call write('fpm.toml', 'name = "p"' // LINE // '[extra.fo]' // LINE // 'inputs = ["data", "extra.txt"]' // LINE)
            call has('test', 0, '2 tests passed')
            call write('other.txt', 'x')
            call has('test', 0, '(0 run')
            call write('extra.txt', 'x')
            call has('test', 0, '(2 run')
            call file_remove(here // '/extra.txt', status)
            call has('test', 0, '(0 run')                      ! that state has passed before
        case ('helper')
            ! a test that starts a program of the project depends on it
            call write('test/t_c.f90', 'program t_c' // LINE // 'integer :: e' // LINE // &
                'call execute_command_line("build/fo/bin/p > /dev/null", exitstat=e)' // LINE // 'if (e /= 0) error stop 1' // &
                LINE // &
                'end program' // LINE)
            call has('test t_c', 0, '1 tests passed')
            call write('app/main.f90', 'program p' // LINE // 'error stop 3' // LINE // 'end program' // LINE)
            call has('test t_c', 1, 'FAIL t_c')
        case ('arguments')
            ! for a test that fpm.toml lists and for one that is only found
            call write('test/t_x.f90', 'program t_x' // LINE // 'character(len=9) :: v' // LINE // &
                'call get_command_argument(2, v)' // LINE // 'if (v /= "two") error stop 1' // LINE // 'end program' // LINE)
            call write('test/t_y.f90', 'program t_y' // LINE // 'character(len=9) :: v' // LINE // &
                'call get_command_argument(1, v)' // LINE // 'if (v /= "y") error stop 1' // LINE // 'end program' // LINE)
            call write('fpm.toml', 'name = "p"' // LINE // '[[test]]' // LINE // 'name = "t_y"' // LINE // 'main = "t_y.f90"' // &
                LINE // '[extra.fo.test-args]' // LINE // 't_x = ["one", "two"]' // LINE // 't_y = ["y"]' // LINE)
            call has('test', 0, '4 tests passed')
            call write('fpm.toml', 'name = "p"' // LINE)
            call has('test', 1, 'FAIL t_x')
        case ('failure')
            call write('data/wanted.txt', '99' // LINE)
            call has('test', 1, 'FAIL t_b')
            call has('test', 1, 'FAIL t_b')                    ! a failure is never kept
            call write('data/wanted.txt', '11' // LINE)
            call has('test', 0, '2 tests passed')
        case ('second_folder')
            call has('test', 0, '2 tests passed')
            here = top // '/two'
            call project()
            call has('test', 0, '2 tests passed (0 run')
            call has('build', 0, '(0 steps run')
        case ('test_cases')
            call write('test/t_c.f90', 'program t_c' // LINE // 'character(len=20) :: v' // LINE // &
                'call get_environment_variable("FO_TEST_LIST", v)' // LINE // 'if (v == "1") then' // LINE // &
                'print "(a)", "fo-case good", "fo-case bad"' // LINE // 'stop' // LINE // 'end if' // LINE // &
                'call get_environment_variable("FO_TEST_CASE", v)' // LINE // 'if (v /= "good") error stop 1' // LINE // &
                'end program' // LINE)
            call has('test --list', 0, 't_c::bad')
            call has('test t_c::good', 0, '1 tests passed')
            call has('test', 1, 'FAIL t_c::bad')
            call has('test t_c::missing', 2, 'missing')
            ! the cases are the lines of a file, which is missing at first and then grows
            call write('test/t_c.f90', 'program t_c' // LINE // 'character(len=20) :: v' // LINE // &
                'call get_environment_variable("FO_TEST_LIST", v)' // LINE // 'if (v /= "1") stop' // LINE // &
                'open(10, file="names", status="old")' // LINE // 'do' // LINE // 'read(10, "(a)", end=1) v' // LINE // &
                'print "(2a)", "fo-case ", trim(v)' // LINE // 'end do' // LINE // '1 end program' // LINE)
            call has('test --list', 0, 't_c')
            call write('names', 'first' // LINE)
            call has('test --list', 0, 't_c::first')
            call write('names', 'first' // LINE // 'second' // LINE)
            call has('test --list', 0, 't_c::second')
        case ('timeout')
            call write('fpm.toml', 'name = "p"' // LINE // '[extra.fo]' // LINE // 'test-timeout = 1' // LINE)
            call write('test/t_c.f90', 'program t_c' // LINE // 'integer, volatile :: k' // LINE // 'do' // LINE // 'k = 1' // &
                LINE // &
                'end do' // LINE // 'end program' // LINE)
            call has('test t_c', 1, 'FAIL t_c')
        case ('skipped')
            call write('test/t_skipped.f90', 'program t_skipped' // LINE // 'print "(a)", "needs a tape"' // LINE // &
                'stop 77, quiet=.true.' // LINE // 'end program' // LINE)
            call has('test', 0, '2 tests passed, 1 skipped')
            call has('test', 0, 'skipped t_skipped: needs a tape')      ! not remembered as passed
        case ('slow')
            call write('test/t_slow.f90', 'program t_slow' // LINE // 'error stop 1' // LINE // 'end program' // LINE)
            call has('test', 0, '2 tests passed')
            call has('test --all', 1, 'FAIL t_slow')
        case ('loose_files')
            ! no `use` names them, so the linker has to find them
            call write('src/loose.f90', 'integer function loose()' // LINE // 'loose = 5' // LINE // 'end function' // LINE)
            call write('src/c.c', 'int from_c(void) { return 7; }' // LINE)
            call write('app/main.f90', 'program p' // LINE // 'interface' // LINE // &
                'integer(4) function g() bind(C, name="from_c")' // &
                LINE // 'end function' // LINE // 'end interface' // LINE // 'integer, external :: loose' // LINE // &
                'print "(a,i0)", "value ", loose() + g()' // LINE // 'end program' // LINE)
            call has('run p', 0, 'value 12')
            call write('src/c.c', 'int from_c(void) { return 8; }' // LINE)
            call has('exec p', 0, 'value 13')
        case ('circle')
            call write('src/a.f90', 'module a' // LINE // 'use b' // LINE // 'end module' // LINE)
            call has('build', 2, 'circle')
        case ('macro')
            call write('fpm.toml', 'name = "p"' // LINE // '[preprocess.cpp]' // LINE // 'macros = ["VALUE=1"]' // LINE)
            call write('app/main.f90', 'program p' // LINE // 'print "(a,i0)", "value ", VALUE' // LINE // 'end program' // LINE)
            call has('run p', 0, 'value 1')
            call write('fpm.toml', 'name = "p"' // LINE // '[preprocess.cpp]' // LINE // 'macros = ["VALUE=2"]' // LINE)
            call has('run p', 0, 'value 2')
            call write('fpm.toml', 'name = "p"' // LINE // 'version = "3"' // LINE // '[preprocess.cpp]' // LINE // &
                'macros = ["VALUE={version}"]' // LINE)
            call has('run p', 0, 'value 3')
        case ('one_file')
            call write('x/one.f90', 'program one' // LINE // 'use two' // LINE // 'print "(a,i0)", "value ", V' // LINE // &
                'end program' // LINE)
            call write('x/two.f90', 'module two' // LINE // 'integer, parameter :: V = 6' // LINE // 'end module' // LINE)
            call has('x/one.f90', 0, 'value 6')
        case ('uncommitted')
            ! the push has the broken file, the folder a repaired one
            call write('.gitignore', 'build/' // LINE)
            call write('data/wanted.txt', '99' // LINE)
            call git('init -q -b main')
            call git('add .')
            call git('-c user.name=x -c user.email=x@example.org commit -q -m x')
            call write('data/wanted.txt', '11' // LINE)
            call has('test', 0, '2 tests passed')
            call git('rev-parse HEAD')
            call has('push', 1, 'not pushed', input='refs/heads/main ' // output(:40) // ' refs/heads/main ' // repeat('0', 40) // &
                LINE)
        case ('dependency')
            call write('../lib/fpm.toml', 'name = "lib"' // LINE)
            call write('../lib/src/l.f90', 'module l' // LINE // 'integer, parameter :: L1 = 1' // LINE // 'end module' // LINE)
            call write('fpm.toml', 'name = "p"' // LINE // '[dependencies]' // LINE // 'lib = { path = "../lib" }' // LINE)
            call write('app/main.f90', 'program p' // LINE // 'use l' // LINE // 'print "(a,i0)", "value ", L1' // LINE // &
                'end program' // LINE)
            call has('run p', 0, 'value 1')
            call write('../lib/src/l.f90', 'module l' // LINE // 'integer, parameter :: L1 = 2' // LINE // 'end module' // LINE)
            call has('run p', 0, 'value 2')
            ! its files can be reached, and cleaning takes only the link
            call has('build --with ../lib', 0, 'built')
            if (.not. file_exists(here // '/build/fo/dependencies/lib/src/l.f90')) error stop 'no link'
            call has('clean', 0, '')
            if (.not. file_exists(here // '/../lib/src/l.f90')) error stop 'files of the dependency are gone'
            ! an example may need more than the programs
            call write('../more/fpm.toml', 'name = "more"' // LINE)
            call write('../more/src/m.f90', 'module m' // LINE // 'integer, parameter :: M1 = 1' // LINE // 'end module' // LINE)
            call write('fpm.toml', 'name = "p"' // LINE // '[dev-dependencies]' // LINE // 'more = { path = "../more" }' // LINE)
            call write('app/main.f90', 'program p' // LINE // 'end program' // LINE)
            call write('example/e.f90', 'program e' // LINE // 'use m' // LINE // 'print "(a,i0)", "example ", M1' // LINE // &
                'end program' // LINE)
            call has('build', 0, 'built')
        case ('interrupted')
            ! results that something damaged are made again
            call has('run p', 0, 'value 11')
            call file_remove(here // '/build/fo/bin/p', status)
            call write('build/fo/bin/p', 'broken')
            call has('run p', 0, 'value 11')
        case ('same_name')
            ! a test and a program with one name are two programs
            call write('test/p.f90', 'program p' // LINE // 'print "(a)", "the test"' // LINE // 'end program' // LINE)
            call has('test p', 0, '1 tests passed')
            call has('run p', 0, 'value 11')
        case ('cmake')
            call file_remove(here // '/fpm.toml', status)
            call write('CMakeLists.txt', 'cmake_minimum_required(VERSION 3.20)' // LINE // 'project(p Fortran)' // LINE // &
                'enable_testing()' // LINE // 'add_executable(t_a src/a.f90 test/t_a.f90)' // LINE // &
                'add_test(NAME t_a COMMAND t_a)' // LINE)
            call has('test', 0, '1 tests passed (1 run')
            call has('test', 0, '1 tests passed (0 run')
            call write('src/a.f90', a('2', '10'))
            call has('test', 1, 'FAIL t_a')
        case ('cmake_compiler')
            ! the one that the option names makes the program, also in a folder that had another
            call file_remove(here // '/fpm.toml', status)
            call write('CMakeLists.txt', 'cmake_minimum_required(VERSION 3.20)' // LINE // 'project(p Fortran)' // LINE // &
                'add_executable(alone test/alone.f90)' // LINE)
            call write('test/alone.f90', 'end' // LINE)
            call write('other-gfortran', '#!/bin/sh' // LINE // 'echo > ' // here // '/used' // LINE // 'exec gfortran "$@"' // &
                LINE)
            call execute_command_line('chmod +x ' // here // '/other-gfortran')
            call has('build', 0, '')
            if (file_exists(here // '/used')) error stop 'the other compiler came without its name'
            call has('build --compiler ./other-gfortran', 0, '')
            if (.not. file_exists(here // '/used')) error stop 'fo did not pass the compiler to cmake'
            call has('build --compiler ./no-gfortran', 2, 'no compiler')
        case ('cmake_cores')
            ! each test needs all cores, and two at once would find the file of the other
            call file_remove(here // '/fpm.toml', status)
            call write('test/alone.f90', 'open(newunit=k, file="busy", status="new")' // LINE // &
                'call execute_command_line("sleep 0.3")' // LINE // 'close(k, status="delete")' // LINE // 'end' // LINE)
            call write('CMakeLists.txt', 'cmake_minimum_required(VERSION 3.20)' // LINE // 'project(p Fortran)' // LINE // &
                'enable_testing()' // LINE // 'add_executable(alone test/alone.f90)' // LINE // &
                'add_test(NAME one COMMAND alone)' // LINE // 'add_test(NAME two COMMAND alone)' // LINE // &
                'add_test(NAME three COMMAND alone)' // LINE // &
                'set_tests_properties(one two PROPERTIES PROCESSORS 9999)' // LINE // &
                'set_tests_properties(three PROPERTIES RUN_SERIAL ON)' // LINE)
            call has('test', 0, '3 tests passed')
        case ('wrong_name')
            call has('test nothing', 2, 'no test')
            call has('build nothing', 2, 'no program')
        end select
    end subroutine run_case

    subroutine project()
        !! `p` shows N + f() = 11 by way of `b`. t_a tests f, t_b compares with a file.
        call write('fpm.toml', 'name = "p"' // LINE)
        call write('src/a.f90', a('1', '10'))
        call write('src/b.f90', 'module b' // LINE // 'use a' // LINE // 'contains' // LINE // 'integer function g()' // LINE // &
            'g = N + f()' // LINE // 'end function' // LINE // 'end module' // LINE)
        call write('app/main.f90', 'program p' // LINE // 'use b' // LINE // 'print "(a,i0)", "value ", g()' // LINE // &
            'end program' // LINE)
        call write('test/t_a.f90', 'program t_a' // LINE // 'use a' // LINE // 'if (f() /= 1) error stop 1' // LINE // &
            'end program' // LINE)
        call write('test/t_b.f90', 'program t_b' // LINE // 'use b' // LINE // 'integer :: k' // LINE // &
            'open (10, file="data/wanted.txt", status="old")' // &
            LINE // 'read (10, *) k' // LINE // 'if (g() /= k) error stop 1' // LINE // 'end program' // LINE)
        call write('data/wanted.txt', '11' // LINE)
    end subroutine project

    function a(value, constant) result(text)
        character(len=*), intent(in) :: value, constant
        character(len=:), allocatable :: text
        text = 'module a' // LINE // 'integer, parameter :: N = ' // constant // LINE // 'contains' // LINE // &
            'integer function f()' // LINE // 'f = ' // value // LINE // 'end function' // LINE // 'end module' // LINE
    end function a

    function inside(value) result(text)
        character(len=*), intent(in) :: value
        character(len=:), allocatable :: text
        text = 'submodule (a) a_inside' // LINE // 'contains' // LINE // 'module procedure f' // LINE // 'f = ' // value // &
            LINE // &
            'end procedure' // LINE // 'end submodule' // LINE
    end function inside

    subroutine write(path, text)
        character(len=*), intent(in) :: path, text
        call folder_create(here // '/' // path(:index(path, '/', back=.true.)), status, parents=.true.)
        call file_write_all(here // '/' // path, text, status)
        if (.not. status%ok()) error stop 'cannot write'
    end subroutine write

    subroutine has(command, wanted_code, wanted, input)
        !! Calls fo and expects its exit code and a part of what it writes.
        character(len=*), intent(in) :: command, wanted
        integer, intent(in) :: wanted_code
        character(len=*), intent(in), optional :: input
        call start(fo, command, input)
        if (code == wanted_code .and. index(output, wanted) > 0) return
        n_wrong = n_wrong + 1
        print '(5a,i0,2a)', 'fo ', command, ' should say "', wanted, '" and end with ', wanted_code, ', but:', LINE
        print '(i0,2a)', code, ' ', output
    end subroutine has

    subroutine hides(command, text)
        !! Calls fo, which succeeds without saying this.
        character(len=*), intent(in) :: command, text
        call start(fo, command)
        if (code == 0 .and. index(output, text) == 0) return
        n_wrong = n_wrong + 1
        print '(6a)', 'fo ', command, ' should not say "', text, '", but: ', output
    end subroutine hides

    subroutine git(command)
        character(len=*), intent(in) :: command
        call start('git', command)
        if (code /= 0) error stop 'git'
    end subroutine git

    subroutine start(program, command, input)
        use fo_text, only: words
        character(len=*), intent(in) :: program, command
        character(len=*), intent(in), optional :: input
        type(job_t) :: job
        type(program_result_t) :: result
        character(len=:), allocatable :: error
        job%program = program
        call words(command, job%arguments)
        call folder_open(job%folder, here, status)
        allocate (job%environment)
        call environment_copy(job%environment)
        call environment_set(job%environment, 'FO_CACHE_DIR', top // '/cache')
        call environment_set(job%environment, 'FO_INSIDE')
        call environment_set(job%environment, 'GIT_CONFIG_GLOBAL', '/dev/null')     ! no signatures, no hooks
        call environment_set(job%environment, 'FO_TEST_CASE')
        call environment_set(job%environment, 'FC')
        call environment_set(job%environment, 'GIT_DIR')
        call environment_set(job%environment, 'GIT_WORK_TREE')
        call environment_set(job%environment, 'GIT_INDEX_FILE')
        if (present(input)) then
            call program_run(job, result, status, input=input, output=output, error=error)
        else
            call program_run(job, result, status, output=output, error=error)
        end if
        if (.not. status%ok()) error stop 'cannot start'
        code = result%exit_code
        output = output // error
    end subroutine start

end program test_fo
