program test_lint_guard_cli
    !! `fo lint --guard BASE` fails on weakened contracts, new assumptions,
    !! new unsafe markers and looser test tolerances until a commit carries
    !! Safety-sign-off.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, make_directory, join_path, write_text
    use fo_test_harness, only: assert_equal_integer, assert_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(:), allocatable :: driver, scratch, project, cache
    type(process_result_t) :: result

    call resolve_driver(driver)
    call make_scratch('fo-lint-guard-cli', scratch)
    project = join_path(scratch, 'project')
    cache = join_path(scratch, 'cache')
    call make_directory(join_path(project, 'src'))
    call make_directory(join_path(project, 'test'))
    call write_text(join_path(project, 'fpm.toml'), 'name = "guard_oracle"'//nl)
    call write_text(join_path(project, 'src/solver.f90'), solver_source( &
        '        !$fo require(lda >= max(1, m))', ''))
    call write_text(join_path(project, 'test/test_solver.f90'), &
        'program test_solver'//nl// &
        '    real, parameter :: rtol = 1.0e-12'//nl// &
        '    print *, rtol'//nl// &
        'end program test_solver'//nl)
    call git('init -q')
    call git('add -A')
    call git('-c user.name=t -c user.email=t@t commit -q -m base')

    call lint([character(len=32) :: 'lint', '--guard', 'HEAD'])
    call assert_equal_integer(result%exit_code, 0, 'unchanged tree passes')

    call write_text(join_path(project, 'src/solver.f90'), solver_source( &
        '        !$fo require(lda >= 0)', '        !$fo unsafe(global): cache'))
    call write_text(join_path(project, 'test/test_solver.f90'), &
        'program test_solver'//nl// &
        '    real, parameter :: rtol = 1.0e-8'//nl// &
        '    print *, rtol'//nl// &
        'end program test_solver'//nl)
    call lint([character(len=32) :: 'lint', '--guard', 'HEAD'])
    call assert_equal_integer(result%exit_code, 1, 'weakening fails')
    call assert_contains(result%stdout, 'guard: src/solver.f90:5: contract removed or &
        &changed: !$fo require(lda >= max(1, m))', 'changed require')
    call assert_contains(result%stdout, 'unsafe marker added: !$fo unsafe(global): cache', &
        'new marker')
    call assert_contains(result%stdout, 'guard: test/test_solver.f90:2: tolerance &
        &loosened', 'larger tolerance')

    call git('add -A')
    call git('-c user.name=t -c user.email=t@t commit -q -m change '// &
        '-m "Safety-sign-off: Reviewer"')
    call lint([character(len=32) :: 'lint', '--guard', 'HEAD~1'])
    call assert_equal_integer(result%exit_code, 0, 'signed-off change passes')
    call assert_contains(result%stdout, 'signed off', 'sign-off reported')
    call finish_assertions()

contains

    function solver_source(contract, marker) result(text)
        character(len=*), intent(in) :: contract, marker
        character(len=:), allocatable :: text

        text = 'module solver'//nl// &
            'contains'//nl// &
            '    subroutine solve(m, lda)'//nl// &
            '        integer, intent(in) :: m, lda'//nl// &
            contract//nl// &
            marker//nl// &
            '        print *, m, lda'//nl// &
            '    end subroutine solve'//nl// &
            'end module solver'//nl
    end function solver_source

    subroutine git(arguments)
        character(len=*), intent(in) :: arguments
        integer :: status

        call execute_command_line('git -C '//project//' '//arguments, exitstat=status)
        call assert_equal_integer(status, 0, 'git '//arguments)
    end subroutine git

    subroutine lint(words)
        character(len=*), intent(in) :: words(:)
        type(string_list_t) :: arguments
        integer :: k

        do k = 1, size(words)
            call list_add(arguments, trim(words(k)))
        end do
        call run_fo(driver, arguments, project, cache, result)
    end subroutine lint

end program test_lint_guard_cli
