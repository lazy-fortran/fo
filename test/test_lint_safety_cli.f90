program test_lint_safety_cli
    !! `fo lint` checks a project file by file in module dependency order:
    !! a module allocatable that a program uses before any call allocates it
    !! on every path is reported at the call with its call chain, a definite
    !! finding fails the run, and the unsafe inventory counts markers.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, make_directory, join_path, write_text
    use fo_test_harness, only: assert_equal_integer, assert_contains, &
        assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    use fo_fs, only: fs_find_executable
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(:), allocatable :: driver, scratch, project, cache
    type(process_result_t) :: result
    character(len=4096) :: solver_path
    logical :: have_solver

    call resolve_driver(driver)
    call make_scratch('fo-lint-safety-cli', scratch)
    project = join_path(scratch, 'project')
    cache = join_path(scratch, 'cache')
    call make_directory(join_path(project, 'src'))
    call make_directory(join_path(project, 'app'))
    call write_text(join_path(project, 'fpm.toml'), 'name = "safety_oracle"'//nl)
    call write_text(join_path(project, 'src/fields.f90'), &
        'module fields'//nl// &
        '    implicit none'//nl// &
        '    real, allocatable :: m_e(:)'//nl// &
        'contains'//nl// &
        '    subroutine alloc_fields(n)'//nl// &
        '        integer, intent(in) :: n'//nl// &
        '        allocate (m_e(n))'//nl// &
        '    end subroutine alloc_fields'//nl// &
        'end module fields'//nl)
    call write_text(join_path(project, 'src/physics.f90'), &
        'module physics'//nl// &
        '    use fields, only: m_e, alloc_fields'//nl// &
        '    implicit none'//nl// &
        'contains'//nl// &
        '    subroutine update(ideal)'//nl// &
        '        logical, intent(in) :: ideal'//nl// &
        '        !$fo unsafe(global): fields are shared by design'//nl// &
        '        if (.not. ideal) call alloc_fields(8)'//nl// &
        '        m_e = 0.0'//nl// &
        '    end subroutine update'//nl// &
        'end module physics'//nl)
    call write_text(join_path(project, 'app/main.f90'), &
        'program main'//nl// &
        '    use physics, only: update'//nl// &
        '    implicit none'//nl// &
        '    logical :: ideal'//nl// &
        '    read (*, *) ideal'//nl// &
        '    call update(ideal)'//nl// &
        'end program main'//nl)

    call lint([character(len=32) :: 'lint'])
    call assert_not_contains(result%stdout, '[802', &
        'possible findings below the precision target are off by default')
    call assert_contains(result%stdout, '1 possible finding(s) not shown', &
        'the default output counts what it hides')
    call lint([character(len=32) :: 'lint', '--possible=802'])
    call assert_contains(result%stdout, 'app/main.f90:6:5: warning [802 allocation] m_e may &
        &not be allocated when update uses it at physics.f90:9 (call chain main > &
        &update)', 'whole-program finding at the call with its chain')
    call assert_contains(result%stdout, '0 safety error(s), 1 safety warning(s)', &
        'summary line')
    call assert_equal_integer(result%exit_code, 0, 'possible findings do not fail')
    call assert_not_contains(result%stdout, '/app/main.f90', &
        'paths are relative to the project root')

    call lint([character(len=32) :: 'lint', '--all'])
    call assert_contains(result%stdout, '[802 allocation]', '--all shows every possible finding')
    call lint([character(len=32) :: 'lint', '--no-safety'])
    call assert_not_contains(result%stdout, '802', 'safety checks can be skipped')

    call lint([character(len=32) :: 'lint', '--unsafe-inventory'])
    call assert_contains(result%stdout, 'global        1               1', &
        'one marked and one unmarked procedure writing module state')
    call assert_contains(result%stdout, 'fields are shared by design', &
        'inventory lists the reason')
    call lint([character(len=32) :: 'lint', '--strict'])
    call assert_contains(result%stdout, '[802 allocation]', '--strict shows possible findings')
    call assert_contains(result%stdout, 'strict: 1 unsafe site(s) without a marker, '// &
        '0 procedure(s) and 0 file(s) that cannot be analysed', 'what is open')
    call assert_equal_integer(result%exit_code, 1, '--strict fails on open findings')
    call strict_project()

    call write_text(join_path(project, 'app/main.f90'), &
        'program main'//nl// &
        '    use fields, only: m_e'//nl// &
        '    implicit none'//nl// &
        '    m_e = 1.0'//nl// &
        'end program main'//nl)
    call lint([character(len=32) :: 'lint'])
    call assert_contains(result%stdout, 'app/main.f90:4:5: error [801 allocation] m_e is &
        &assigned but not allocated', 'definite finding in the program')
    call assert_equal_integer(result%exit_code, 1, 'a definite finding fails')

    call write_text(join_path(project, 'app/main.f90'), &
        'program main'//nl// &
        '    implicit none'//nl// &
        '    real :: t(4)'//nl// &
        '    integer :: i'//nl// &
        '    do i = 1, 4'//nl// &
        '        t(i + 1) = 0.0'//nl// &
        '    end do'//nl// &
        '    print *, t'//nl// &
        'end program main'//nl)
    call lint([character(len=32) :: 'lint', '--all'])
    call assert_contains(result%stdout, 'main.f90:6:11: error: above the upper bound in &
        &the last round of a loop', 'index of the last round')
    call assert_not_contains(result%stdout, '[806', 'one message for one mistake')
    call assert_equal_integer(result%exit_code, 1, 'a wrong index fails')

    call write_text(join_path(project, 'src/solver.f90'), &
        'module solver'//nl// &
        '    implicit none'//nl// &
        'contains'//nl// &
        '    subroutine solve(m, lda)'//nl// &
        '        integer, intent(in) :: m, lda'//nl// &
        '        !$fo require(lda >= max(1, m))'//nl// &
        '        print *, m, lda'//nl// &
        '    end subroutine solve'//nl// &
        'end module solver'//nl)
    call write_text(join_path(project, 'app/main.f90'), &
        'program main'//nl// &
        '    use solver, only: solve'//nl// &
        '    implicit none'//nl// &
        '    integer :: n'//nl// &
        '    read (*, *) n'//nl// &
        '    call solve(4, 0)'//nl// &
        '    if (n < 1 .or. n > 9) stop'//nl// &
        '    call solve(n, n)'//nl// &
        'end program main'//nl)
    call lint([character(len=32) :: 'lint'])
    call assert_contains(result%stdout, 'app/main.f90:6:5: error [817 contract] &
        &require(lda >= max(1, m)) of solve does not hold', 'violated precondition')
    call fs_find_executable('z3', solver_path, have_solver)
    if (have_solver) then
        call assert_not_contains(result%stdout, 'is not proven', &
            'z3 proves lda >= max(1, m) for 1 <= n <= 9')
    else
        call assert_contains(result%stdout, 'app/main.f90:8:5: warning [818 contract]', &
            'without a solver the obligation stays open')
    end if

    ! A fetched dependency supplies the summary of the procedure the parallel
    ! loop calls; its own findings are not the project's.
    call make_directory(join_path(project, 'build/dependencies/numlib/src'))
    call write_text(join_path(project, 'build/dependencies/numlib/.git'), &
        'gitdir: elsewhere'//nl)
    call write_text(join_path(project, 'build/dependencies/numlib/src/numlib.f90'), &
        'module numlib'//nl// &
        '    implicit none'//nl// &
        'contains'//nl// &
        '    pure subroutine weights(n, x, w)'//nl// &
        '        integer, intent(in) :: n'//nl// &
        '        real, intent(in) :: x(n)'//nl// &
        '        real, intent(out) :: w(n)'//nl// &
        '        w = 2*x'//nl// &
        '    end subroutine weights'//nl// &
        '    subroutine unused()'//nl// &
        '        real :: z'//nl// &
        '        print *, z'//nl// &
        '    end subroutine unused'//nl// &
        'end module numlib'//nl)
    call write_text(join_path(project, 'app/main.f90'), &
        'program main'//nl// &
        '    use numlib, only: weights'//nl// &
        '    implicit none'//nl// &
        '    integer, parameter :: m = 4096'//nl// &
        '    real :: nodes(3), w(3, 8), h(m)'//nl// &
        '    integer :: i, first, last'//nl// &
        '    nodes = 1.0'//nl// &
        '    !$omp parallel do'//nl// &
        '    do i = 1, 8'//nl// &
        '        call weights(3, nodes, w(:, i))'//nl// &
        '    end do'//nl// &
        '    !$omp end parallel do'//nl// &
        '    !$omp parallel do private(last)'//nl// &
        '    do first = 1, m, 64'//nl// &
        '        last = min(m, first + 63)'//nl// &
        '        h(first:last) = 0.0'//nl// &
        '    end do'//nl// &
        '    !$omp end parallel do'//nl// &
        '    print *, w, h'//nl// &
        'end program main'//nl)
    call lint([character(len=32) :: 'lint', '--all'])
    call assert_not_contains(result%stdout, 'shared variable nodes', &
        'the dependency summary shows that weights only reads x')
    call assert_not_contains(result%stdout, 'numlib.f90', &
        'findings in dependencies are not reported')
    if (have_solver) then
        call assert_not_contains(result%stdout, 'shared variable h', &
            'z3 proves that sections of width 64 at step 64 are disjoint')
    else
        call assert_contains(result%stdout, 'app/main.f90:16:9: warning [812 race]', &
            'without a solver the element write stays open')
    end if
    call finish_assertions()

contains

    subroutine strict_project()
        !! One procedure at a time decides: safe, unproven, goto, unmarked and
        !! marked pointer.
        character(:), allocatable :: root

        root = join_path(scratch, 'strict')
        call make_directory(join_path(root, 'src'))
        call write_text(join_path(root, 'fpm.toml'), 'name = "strict"'//nl)
        call strict_case(root, 'k = 1'//nl//'if (n > 3) k = 2'//nl//'print *, k', 0, 'proven')
        call strict_case(root, 'if (n > 3) k = 2'//nl//'print *, k', 1, 'possible')
        call strict_case(root, 'k = 1'//nl//'if (n > 3) goto 10'//nl//'k = 2'//nl// &
            '10 print *, k', 1, 'goto')
        call strict_case(root, 'integer, pointer :: p'//nl//'k = n'//nl//'allocate (p)'//nl// &
            'p = k'//nl//'print *, p'//nl//'deallocate (p)', 1, 'pointer without marker')
        call strict_case(root, '!$fo unsafe(pointer): owned and freed here'//nl// &
            'integer, pointer :: p'//nl//'k = n'//nl//'allocate (p)'//nl//'p = k'//nl// &
            'print *, p'//nl//'deallocate (p)', 0, 'pointer with marker')
    end subroutine strict_project

    subroutine strict_case(root, body, status, what)
        character(len=*), intent(in) :: root, body, what
        integer, intent(in) :: status
        character(:), allocatable :: old

        call write_text(join_path(root, 'src/m.f90'), 'module m'//nl//'implicit none'//nl// &
            'contains'//nl//'subroutine s(n)'//nl//'integer, intent(in) :: n'//nl// &
            'integer :: k'//nl//body//nl//'end subroutine s'//nl//'end module m'//nl)
        old = project
        project = root
        call lint([character(len=32) :: 'lint', '--strict'])
        project = old
        call assert_equal_integer(result%exit_code, status, '--strict: '//what)
        call assert_not_contains(result%stdout, '[-W', 'only the safety checks decide: '//what)
    end subroutine strict_case

    subroutine lint(words)
        character(len=*), intent(in) :: words(:)
        type(string_list_t) :: arguments
        integer :: k

        do k = 1, size(words)
            call list_add(arguments, trim(words(k)))
        end do
        call run_fo(driver, arguments, project, cache, result)
    end subroutine lint

end program test_lint_safety_cli
