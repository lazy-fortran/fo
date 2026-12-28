program test_time_limit_cli
    !! `fo test --time SECONDS`: the case that failed last runs first, others
    !! follow until the time is up, and the rest is named as not run. Each run
    !! tells which cases fail now or pass again. Runs the driver named by FO.
    use fo_test_harness, only: process_result_t, string_list_t, list_add, make_scratch, &
        join_path, write_text, read_text, remove_tree, assert_true, assert_contains, &
        assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character, parameter :: nl = achar(10)
    character(:), allocatable :: driver, scratch, project, broken, ran, order
    type(process_result_t) :: result
    integer :: n_ran, k

    call resolve_driver(driver)
    call make_scratch('fo-time-limit-cli', scratch)
    project = join_path(scratch, 'project')
    broken = join_path(scratch, 'broken')
    ran = join_path(scratch, 'ran')
    call write_project()

    call write_text(broken, '3')
    call run([character(len=8) :: '--rerun'])
    call assert_not_contains(result%stderr, 'newly failing', &
        'a first run has nothing to compare with: '//result%stderr)

    call write_text(ran, '')
    call run([character(len=8) :: '--rerun', '--time', '1', '--seed', '5'])
    order = read_text(ran)
    call assert_true(index(order, 'c3'//nl) == 1, 'the failed case runs first: '//order)
    n_ran = count([(order(k:k) == nl, k = 1, len(order))])
    call assert_true(n_ran >= 2 .and. n_ran < 12, &
        'others follow until the time is up: '//order)
    call assert_contains(result%stderr, ' of 12 case(s) not run in 1 s', &
        'the rest is counted: '//result%stderr)

    call write_text(broken, '7')
    call run([character(len=8) :: '--rerun'])
    call assert_contains(result%stderr, 'passes again: 1'//nl//'  test_many::c3', &
        'a repaired case is named: '//result%stderr)
    call assert_contains(result%stderr, 'newly failing: 1'//nl//'  test_many::c7', &
        'a new failure is named: '//result%stderr)

    call remove_tree(scratch)
    call finish_assertions()

contains

    subroutine run(options)
        character(len=*), intent(in) :: options(:)
        type(string_list_t) :: arguments, environment
        integer :: i

        call list_add(environment, 'FO_JOBS=1')
        call list_add(arguments, 'test')
        call list_add(arguments, '--retries')
        call list_add(arguments, '0')
        do i = 1, size(options)
            call list_add(arguments, trim(options(i)))
        end do
        call run_fo(driver, arguments, project, join_path(scratch, 'cache'), result, &
            environment, 60000)
    end subroutine run

    subroutine write_project()
        !! Twelve cases of a quarter of a second. A case fails if its number
        !! stands in the file `broken`.
        call write_text(join_path(project, 'fpm.toml'), 'name = "limited"'//nl)
        call write_text(join_path(project, 'src/limited.f90'), &
            'module limited'//nl//'end module'//nl)
        call write_text(join_path(project, 'test/test_many.f90'), &
            'program test_many'//nl//'implicit none'//nl// &
            'character(len=20) :: name, number'//nl//'integer :: status, i, unit'//nl// &
            "call get_environment_variable('FO_TEST_'//'LIST', name, status=status)"//nl// &
            'if (status == 0) then'//nl//'do i = 1, 12'//nl// &
            "print '(a,i0)', 'fo-case c', i"//nl//'end do'//nl//'stop'//nl//'end if'//nl// &
            "call get_environment_variable('FO_TEST_'//'CASE', name)"//nl// &
            "open (newunit=unit, file='"//ran//"', position='append')"//nl// &
            "write (unit, '(a)') trim(name)"//nl//'close (unit)'//nl// &
            "call execute_command_line('sleep 0.25')"//nl// &
            "open (newunit=unit, file='"//broken//"')"//nl// &
            "read (unit, '(a)') number"//nl// &
            "if (name(2:) == number) error stop 'broken'"//nl//'end program'//nl)
    end subroutine write_project
end program test_time_limit_cli
