program test_changed_cmake_cli
    !! fo changed in a CMake project: the modules that differ from Git HEAD and
    !! their users, not the unedited ones and not copies in a build tree.
    use fo_test_harness, only: string_list_t, process_result_t, list_add, &
        make_scratch, remove_tree, join_path, write_text, assert_true, &
        assert_equal_integer, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(:), allocatable :: driver, scratch, project
    type(string_list_t) :: arguments
    type(process_result_t) :: result
    character(len=1), parameter :: nl = new_line('a')

    call resolve_driver(driver)
    call make_scratch('fo-changed-cmake', scratch)
    project = join_path(scratch, 'project')
    call write_text(project//'/CMakeLists.txt', &
        'cmake_minimum_required(VERSION 3.20)'//nl// &
        'project(changed LANGUAGES Fortran)'//nl// &
        'add_executable(main src/base.f90 src/other.f90 src/main.f90)'//nl)
    call write_text(project//'/.gitignore', 'out/'//nl)
    call write_text(project//'/src/base.f90', 'module base'//nl//'end module base'//nl)
    call write_text(project//'/src/other.f90', &
        'module other'//nl//'end module other'//nl)
    call write_text(project//'/src/main.f90', &
        'program main'//nl//'use base'//nl//'end program main'//nl)
    call write_text(project//'/out/CMakeCache.txt', nl)
    call write_text(project//'/out/copy.f90', 'module copy'//nl//'end module copy'//nl)
    call execute_command_line('cd "'//project//'" && git init -q && git add . && '// &
        'git -c user.name=t -c user.email=t@t.invalid commit -q -m start')

    call list_add(arguments, 'changed')
    call run_fo(driver, arguments, project, scratch//'/cache', result)
    call assert_equal_integer(result%exit_code, 0, 'an unedited project is listed')
    call assert_true(index(result%stdout, 'all 3 modules') > 0, &
        'an unedited project has three modules and no change')

    call write_text(project//'/src/base.f90', &
        'module base'//nl//'integer :: n'//nl//'end module base'//nl)
    call run_fo(driver, arguments, project, scratch//'/cache', result)
    call assert_equal_integer(result%exit_code, 0, 'an edited project is listed')
    call assert_true(index(result%stdout, 'changed (1):') > 0 .and. &
        index(result%stdout, 'affected (2):') > 0, &
        'the edited module is changed and its user affected')
    call assert_true(index(result%stdout, 'other') == 0 .and. &
        index(result%stdout, 'copy') == 0, &
        'an unedited module and a build tree copy are not listed')
    call remove_tree(scratch)
    call finish_assertions()
end program test_changed_cmake_cli
