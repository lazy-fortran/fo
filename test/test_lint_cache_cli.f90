program test_lint_cache_cli
    !! A second `fo lint` takes the warnings of gfortran from the store. A
    !! changed file or a changed module it uses is compiled again.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, make_directory, join_path, write_text
    use fo_test_harness, only: set_mode, assert_equal_integer, assert_contains, &
        assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(len=*), parameter :: WARNING = 'src/user.f90:4:'
    character(:), allocatable :: driver, scratch, project, cache, log
    type(process_result_t) :: result

    call resolve_driver(driver)
    call make_scratch('fo-lint-cache-cli', scratch)
    project = join_path(scratch, 'project')
    cache = join_path(scratch, 'cache')
    log = join_path(scratch, 'calls')
    call make_directory(join_path(project, 'src'))
    call make_directory(join_path(project, 'build/mod'))
    call make_directory(join_path(scratch, 'bin'))
    call write_compiler()
    call write_text(join_path(project, 'fpm.toml'), 'name = "lint_cache"'//nl)
    call write_text(join_path(project, 'src/user.f90'), &
        'program user'//nl// &
        '    use values, only: x'//nl// &
        '    integer :: i'//nl// &
        '    i = x'//nl// &
        '    print *, i'//nl// &
        'end program user'//nl)

    call write_values('real')
    call lint()
    call assert_contains(result%stdout, WARNING, 'first run: conversion warning')
    call assert_equal_integer(calls(), 2, 'first run: both files compiled')
    call lint()
    call assert_contains(result%stdout, WARNING, 'second run: same warning')
    call assert_equal_integer(calls(), 0, 'second run: nothing compiled')

    call write_values('integer')
    call lint()
    call assert_not_contains(result%stdout, WARNING, 'other module: no warning')
    call assert_equal_integer(calls(), 2, 'other module: module and user compiled')

    call write_values('real')
    call lint()
    call assert_contains(result%stdout, WARNING, 'first module again: its warning')
    call assert_equal_integer(calls(), 0, 'first module again: nothing compiled')
    call finish_assertions()

contains

    subroutine write_compiler()
        !! gfortran with a line in `log` for each -fsyntax-only call.
        character(len=:), allocatable :: file

        file = join_path(scratch, 'bin/gfortran')
        call write_text(file, '#!/bin/sh'//nl// &
            'case "$*" in *-fsyntax-only*) echo call >> '//log//';; esac'//nl// &
            'PATH=${PATH#*:} exec gfortran "$@"'//nl)
        call set_mode(file, int(o'755'))
    end subroutine write_compiler

    subroutine write_values(type_name)
        character(len=*), intent(in) :: type_name
        integer :: status

        call write_text(join_path(project, 'src/values.f90'), &
            'module values'//nl// &
            '    '//type_name//', parameter :: x = 2.5'//nl// &
            'end module values'//nl)
        call execute_command_line('gfortran -w -fsyntax-only -J '//project// &
            '/build/mod '//project//'/src/values.f90', exitstat=status)
        call assert_equal_integer(status, 0, 'module of '//type_name)
    end subroutine write_values

    integer function calls()
        !! Calls since the last question.
        integer :: unit, status
        character(len=8) :: line

        calls = 0
        open (newunit=unit, file=log, status='old', iostat=status)
        if (status /= 0) return
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            calls = calls + 1
        end do
        close (unit, status='delete')
    end function calls

    subroutine lint()
        type(string_list_t) :: arguments, environment
        character(len=4096) :: path

        call get_environment_variable('PATH', path)
        call list_add(arguments, 'lint')
        call list_add(environment, 'PATH='//join_path(scratch, 'bin')//':'//trim(path))
        call run_fo(driver, arguments, project, cache, result, environment)
    end subroutine lint

end program test_lint_cache_cli
