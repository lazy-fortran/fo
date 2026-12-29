program test_lint_strict_cli
    !! `fo lint` follows memory, contracts and parallel loops across modules and
    !! dependencies. `fo lint --strict` fails on every place that is neither
    !! proven nor marked unsafe.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, make_directory, join_path, write_text
    use fo_test_harness, only: assert_equal_integer, assert_contains, &
        assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(:), allocatable :: driver, scratch, project, cache
    type(process_result_t) :: result

    call resolve_driver(driver)
    call make_scratch('fo-lint-strict-cli', scratch)
    cache = join_path(scratch, 'cache')
    call test_across_modules()
    call test_dependency()
    call test_macros()
    call test_temporary()
    call test_strict()
    call test_default()
    call finish_assertions()

contains

    subroutine test_across_modules()
        call open_project('modules')
        call write_text(join_path(project, 'src/solver.f90'), &
            'module solver'//nl// &
            '    implicit none'//nl// &
            '    real, allocatable :: work(:)'//nl// &
            'contains'//nl// &
            '    subroutine solve(m, lda)'//nl// &
            '        integer, intent(in) :: m, lda'//nl// &
            '        !$fo require(lda >= max(1, m))'//nl// &
            '        print *, m, lda'//nl// &
            '    end subroutine solve'//nl// &
            'end module solver'//nl)
        call write_text(join_path(project, 'app/main.f90'), &
            'program main'//nl// &
            '    use solver, only: solve, work'//nl// &
            '    implicit none'//nl// &
            '    integer :: n'//nl// &
            '    read (*, *) n'//nl// &
            '    work(1) = 1.0'//nl// &
            '    call solve(4, 0)'//nl// &
            '    call solve(n, n)'//nl// &
            'end program main'//nl)
        call lint(' ')
        call assert_contains(result%stdout, 'app/main.f90:6:5: error: not allocated here', &
            'array of a module that nothing has allocated')
        call assert_contains(result%stdout, 'app/main.f90:7:', 'violated precondition')
        call assert_not_contains(result%stdout, 'app/main.f90:8:', &
            'a call that can be right')
        call assert_equal_integer(result%exit_code, 1, 'a mistake fails')
    end subroutine test_across_modules

    subroutine test_dependency()
        !! The procedure in a fetched dependency decides whether the loop is
        !! right. Mistakes there are not the project's.
        call open_project('dependency')
        call make_directory(join_path(project, 'build/dependencies/numlib/src'))
        call write_text(join_path(project, 'build/dependencies/numlib/.git'), &
            'gitdir: elsewhere'//nl)
        call write_text(join_path(project, 'build/dependencies/numlib/src/numlib.f90'), &
            'module numlib'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine add(x, total)'//nl// &
            '        real, intent(in) :: x'//nl// &
            '        real, intent(inout) :: total'//nl// &
            '        total = total + x'//nl// &
            '    end subroutine add'//nl// &
            '    subroutine unused()'//nl// &
            '        real :: z'//nl// &
            '        print *, z'//nl// &
            '    end subroutine unused'//nl// &
            'end module numlib'//nl)
        call write_text(join_path(project, 'app/main.f90'), &
            'program main'//nl// &
            '    use numlib, only: add'//nl// &
            '    implicit none'//nl// &
            '    real :: x(8), total, part(8)'//nl// &
            '    integer :: i'//nl// &
            '    x = 1.0'//nl// &
            '    total = 0.0'//nl// &
            '    part = 0.0'//nl// &
            '    !$omp parallel do'//nl// &
            '    do i = 1, 8'//nl// &
            '        call add(x(i), total)'//nl// &
            '        call add(x(i), part(i))'//nl// &
            '    end do'//nl// &
            '    !$omp end parallel do'//nl// &
            '    print *, total, part'//nl// &
            'end program main'//nl)
        call lint(' ')
        call assert_contains(result%stdout, 'app/main.f90:11:24: advice: all threads write', &
            'race in a procedure of a dependency')
        call assert_not_contains(result%stdout, 'app/main.f90:12:', 'elements of their own')
        call assert_not_contains(result%stdout, 'numlib.f90', 'mistakes in dependencies')
    end subroutine test_dependency

    subroutine test_macros()
        !! The manifest of a dependency decides which branch counts.
        call open_project('macros')
        call make_directory(join_path(project, 'build/dependencies/host/src'))
        call write_text(join_path(project, 'build/dependencies/host/.git'), &
            'gitdir: elsewhere'//nl)
        call write_text(join_path(project, 'build/dependencies/host/fpm.toml'), &
            'name = "host"'//nl//'[preprocess]'//nl//'cpp.macros = ["HAS_HOST"]'//nl)
        call write_text(join_path(project, 'build/dependencies/host/src/host.F90'), &
            'module host'//nl// &
            '    implicit none'//nl// &
            'contains'//nl// &
            '    subroutine fill(x)'//nl// &
            '        integer, intent(inout) :: x(2)'//nl// &
            '#ifdef HAS_HOST'//nl// &
            '        x(1) = 1'//nl// &
            '#endif'//nl// &
            '    end subroutine fill'//nl// &
            'end module host'//nl)
        call write_text(join_path(project, 'app/main.f90'), &
            'program main'//nl// &
            '    use host, only: fill'//nl// &
            '    implicit none'//nl// &
            '    integer :: x(2)'//nl// &
            '    call fill(x)'//nl// &
            '    print *, x(1)'//nl// &
            'end program main'//nl)
        call lint(' ')
        call assert_not_contains(result%stdout, 'has no value here', &
            'the branch that is compiled gives a value')
    end subroutine test_macros

    subroutine test_temporary()
        !! A copy of an array costs time in the program, not in its tests.
        character(len=*), parameter :: HEAD = '    implicit none'//nl// &
            '    integer :: x(3, 3) = 1'//nl//'    call s(x(1, :))'//nl// &
            'contains'//nl//'    subroutine s(y)'//nl// &
            '        integer, intent(in) :: y(3)'//nl//'        if (y(1) /= 1) error stop 1'//nl// &
            '    end subroutine s'//nl
        call open_project('temporary')
        call make_directory(join_path(project, 'test'))
        call write_text(join_path(project, 'app/main.f90'), &
            'program main'//nl//HEAD//'end program main'//nl)
        call write_text(join_path(project, 'test/check.f90'), &
            'program check'//nl//HEAD//'end program check'//nl)
        call lint(' ')
        call assert_contains(result%stdout, 'app/main.f90:4:11: Warning: Creating array temporary', &
            'in the program')
        call assert_not_contains(result%stdout, 'check.f90:4:11: Warning', 'in a test')
    end subroutine test_temporary

    subroutine test_strict()
        !! One procedure at a time decides.
        call open_project('strict')
        call strict_case('k = 1'//nl//'if (n > 3) k = 2'//nl//'print *, k', 0, 'proven')
        call strict_case('if (n > 3) k = 2'//nl//'print *, k', 1, 'possible')
        call strict_case('k = 1'//nl//'if (n > 3) goto 10'//nl//'k = 2'//nl// &
            '10 print *, k', 1, 'goto')
        call strict_case('integer, pointer :: p'//nl//'k = n'//nl//'allocate (p)'//nl// &
            'p = k'//nl//'print *, p'//nl//'deallocate (p)', 1, 'pointer without marker')
        call strict_case('!$fo unsafe(pointer): owned and freed here'//nl// &
            'integer, pointer :: p'//nl//'k = n'//nl//'allocate (p)'//nl//'p = k'//nl// &
            'print *, p'//nl//'deallocate (p)', 0, 'pointer with marker')
    end subroutine test_strict

    subroutine test_default()
        !! Without an option the project gets the number of unproven places. A
        !! build shows them in changed lines, and the manifest turns them off.
        character(len=*), parameter :: START = 'module m'//nl//'implicit none'//nl//'contains'//nl// &
            'subroutine s(n)'//nl//'integer, intent(in) :: n'//nl//'integer :: k, l'//nl// &
            'if (n > 3) k = 2'//nl//'print *, k'//nl
        character(len=*), parameter :: ENDING = 'end subroutine s'//nl//'end module m'//nl
        type(string_list_t) :: arguments

        call open_project('default')
        call write_text(join_path(project, 'src/m.f90'), START//ENDING)
        call lint(' ')
        call assert_equal_integer(result%exit_code, 0, 'unproven places alone do not fail')
        call assert_contains(result%stdout//result%stderr, '1 place(s) in 1 file(s) not proven', 'their number')
        call lint('src/m.f90')
        call assert_contains(result%stdout, 'm.f90:8:10: advice: perhaps has no value', 'a chosen file gets the list')
        call lint('--no-strict')
        call assert_not_contains(result%stdout//result%stderr, 'not proven', '--no-strict')
        call execute_command_line('cd '//project//' && git init -q && git add -A && '// &
            'git -c user.name=t -c user.email=t@example.org commit -qm start')
        call write_text(join_path(project, 'src/m.f90'), START// &
            'if (n > 4) l = 2'//nl//'print *, l'//nl//ENDING)
        call list_add(arguments, 'build')
        call run_fo(driver, arguments, project, cache, result)
        call assert_equal_integer(result%exit_code, 0, 'a build does not fail with findings')
        call assert_contains(result%stderr, 'm.f90:10:10: advice: perhaps has no value', 'a changed line')
        call assert_not_contains(result%stderr, 'm.f90:8:', 'an old line')
        call write_text(join_path(project, 'fpm.toml'), 'name = "default"'//nl//'[extra.fo]'//nl//'strict = false'//nl)
        call run_fo(driver, arguments, project, cache, result)
        call assert_not_contains(result%stderr, 'perhaps', 'strict = false')
    end subroutine test_default

    subroutine strict_case(body, status, what)
        character(len=*), intent(in) :: body, what
        integer, intent(in) :: status

        call write_text(join_path(project, 'src/m.f90'), 'module m'//nl//'implicit none'//nl// &
            'contains'//nl//'subroutine s(n)'//nl//'integer, intent(in) :: n'//nl// &
            'integer :: k'//nl//body//nl//'end subroutine s'//nl//'end module m'//nl)
        call lint('--strict')
        call assert_equal_integer(result%exit_code, status, '--strict: '//what)
        call assert_not_contains(result%stdout, '[-W', 'only the analysis decides: '//what)
    end subroutine strict_case

    subroutine open_project(name)
        character(len=*), intent(in) :: name

        project = join_path(scratch, name)
        call make_directory(join_path(project, 'src'))
        call make_directory(join_path(project, 'app'))
        call write_text(join_path(project, 'fpm.toml'), 'name = "'//name//'"'//nl)
    end subroutine open_project

    subroutine lint(option)
        character(len=*), intent(in) :: option
        type(string_list_t) :: arguments

        call list_add(arguments, 'lint')
        if (option /= ' ') call list_add(arguments, option)
        call run_fo(driver, arguments, project, cache, result)
    end subroutine lint

end program test_lint_strict_cli
