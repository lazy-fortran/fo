program test_cmake_configure_once_cli
    !! A repeated `fo build` of a configured Ninja tree leaves CMake's build
    !! files alone, so Ninja has nothing to redo afterwards. An edit of a
    !! CMake input still regenerates them.
    use, intrinsic :: iso_c_binding, only: c_long_long
    use fo_fs, only: fs_stat
    use fo_test_harness, only: process_result_t, string_list_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_text, file_exists
    use fo_test_harness, only: remove_tree, assert_equal_integer, assert_true
    use fo_test_harness, only: assert_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo, run_external
    implicit none

    character(len=1), parameter :: nl = achar(10)
    character(:), allocatable :: driver, scratch, project, ninja_file
    type(string_list_t) :: env, arguments, ninja_args
    type(process_result_t) :: result
    integer(c_long_long) :: first, second, bytes
    integer :: probe
    logical :: ok

    call execute_command_line('command -v ninja >/dev/null 2>&1', exitstat=probe)
    if (probe /= 0) then
        write (*, '(a)') 'cmake-configure-once-cli: ninja not installed, skipped'
        stop
    end if
    call resolve_driver(driver)
    call make_scratch('fo-cmake-configure-once', scratch)
    project = join_path(scratch, 'project')
    ninja_file = join_path(project, 'build/build.ninja')
    call write_text(join_path(project, 'CMakeLists.txt'), &
        'cmake_minimum_required(VERSION 3.20)'//nl//'project(once LANGUAGES Fortran)'// &
        nl//'add_executable(one one.f90)'//nl)
    call write_text(join_path(project, 'one.f90'), 'program one'//nl//'end program one'//nl)
    call write_text(join_path(project, 'two.f90'), 'program two'//nl//'end program two'//nl)
    call list_add(env, 'FO_BACKEND=cmake')
    call list_add(env, 'FO_CCACHE=0')
    call list_add(arguments, 'build')

    call run_fo(driver, arguments, project, join_path(scratch, 'cache'), result, env, 240000)
    call assert_equal_integer(result%exit_code, 0, 'first build: '//result%stderr)
    call fs_stat(ninja_file, first, bytes, ok)
    call assert_true(ok, 'the tree is configured with Ninja')
    call run_fo(driver, arguments, project, join_path(scratch, 'cache'), result, env, 240000)
    call assert_equal_integer(result%exit_code, 0, 'second build: '//result%stderr)
    call fs_stat(ninja_file, second, bytes, ok)
    call assert_true(first == second, 'an unchanged tree is not configured again')
    call list_add(ninja_args, '-C')
    call list_add(ninja_args, join_path(project, 'build'))
    call list_add(ninja_args, '-n')
    call list_add(ninja_args, '-d')
    call list_add(ninja_args, 'explain')
    call list_add(ninja_args, 'build.ninja')
    call run_external('ninja', ninja_args, project, result)
    call assert_contains(result%stdout, 'no work to do', &
        'Ninja does not regenerate after fo: '//result%stdout//result%stderr)

    call write_text(join_path(project, 'CMakeLists.txt'), &
        'cmake_minimum_required(VERSION 3.20)'//nl//'project(once LANGUAGES Fortran)'// &
        nl//'add_executable(one one.f90)'//nl//'add_executable(two two.f90)'//nl)
    call run_fo(driver, arguments, project, join_path(scratch, 'cache'), result, env, 240000)
    call assert_equal_integer(result%exit_code, 0, 'build after an edit: '//result%stderr)
    call assert_true(file_exists(join_path(project, 'build/two')), &
        'an edited CMakeLists.txt is configured again')
    call remove_tree(scratch)
    call finish_assertions()
end program test_cmake_configure_once_cli
