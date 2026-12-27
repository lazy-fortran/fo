program test_repeated_modules_cli
    !! Two files with the same module are an error, in the library and among the
    !! tests.
    use fo_test_harness, only: string_list_t, process_result_t, list_add, &
        make_scratch, make_directory, write_text, assert_equal_integer, &
        assert_contains, assert_process_ok, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none
    character(len=1), parameter :: nl = new_line('a')
    character(:), allocatable :: driver, scratch, project
    type(process_result_t) :: result

    call resolve_driver(driver)
    call make_scratch('fo-repeated-modules', scratch)
    project = scratch//'/project'
    call make_directory(project//'/src')
    call make_directory(project//'/test')
    call write_text(project//'/fpm.toml', 'name = "repeated"'//nl)
    call write_text(project//'/src/first.f90', module_text('shape'))
    call write_text(project//'/test/test_one.f90', module_text('helper')// &
        'program test_one'//nl//'use helper'//nl//'if (n /= 1) stop 1'//nl//'end program'//nl)
    call fo('test')
    call assert_process_ok(result, 'each module stands in one file')

    call write_text(project//'/test/test_two.f90', module_text('Helper')// &
        'program test_two'//nl//'use helper'//nl//'if (n /= 1) stop 1'//nl//'end program'//nl)
    call fo('test')
    call assert_equal_integer(result%exit_code, 1, 'a module in two tests')
    call assert_contains(result%stdout//result%stderr, &
        'module helper stands in two files', 'its name')

    call write_text(project//'/src/second.f90', module_text('shape'))
    call fo('build')
    call assert_equal_integer(result%exit_code, 1, 'a module twice in the library')
    call assert_contains(result%stderr, 'module shape stands in two files', 'its name')
    call assert_contains(result%stderr, 'src/first.f90 and ', 'the first file')
    call assert_contains(result%stderr, 'src/second.f90', 'the second file')
    call finish_assertions()

contains

    function module_text(name) result(text)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text

        text = 'module '//name//nl//'integer :: n = 1'//nl//'end module '//name//nl
    end function module_text

    subroutine fo(command)
        character(len=*), intent(in) :: command
        type(string_list_t) :: arguments

        call list_add(arguments, command)
        call run_fo(driver, arguments, project, scratch//'/cache', result)
    end subroutine fo

end program test_repeated_modules_cli
