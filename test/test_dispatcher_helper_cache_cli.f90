program test_dispatcher_helper_cache_cli
    !! A dispatcher links every case module, so `fo test <one case>` must not
    !! recompile hundreds of unchanged case modules or library sources on each
    !! run. A compiler wrapper records every compiled Fortran source:
    !!  - a repeated run compiles nothing, also for a library source whose
    !!    continuation line starts with an identifier such as `submodule_count`;
    !!  - an edit of a library procedure body recompiles only that source,
    !!    and the dispatched case observes the edit.
    use fo_fs, only: fs_find_executable
    use fo_test_harness, only: process_result_t, string_list_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_text, write_lines
    use fo_test_harness, only: remove_tree, set_mode, read_text
    use fo_test_harness, only: assert_true, assert_equal_integer, assert_equal_string
    use fo_test_harness, only: assert_contains, assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = achar(10)
    character(:), allocatable :: driver, scratch, project, log
    character(len=4096) :: real_fc
    type(string_list_t) :: environment
    type(process_result_t) :: result
    logical :: located

    call resolve_driver(driver)
    call make_scratch('fo-dispatcher-helper-cache', scratch)
    project = join_path(scratch, 'project')
    log = join_path(scratch, 'compiles.log')
    call fs_find_executable('gfortran', real_fc, located)
    call assert_true(located, 'gfortran is installed')
    call write_text(join_path(scratch, 'bin/gfortran'), '#!/bin/sh'//nl// &
        'for a in "$@"; do case "$a" in *fo_cap_*) ;; *.f90) echo "$a" >> "'// &
        log//'";; esac; done'//nl//'exec "'//trim(real_fc)//'" "$@"'//nl)
    call set_mode(join_path(scratch, 'bin/gfortran'), int(o'755'))
    call list_add(environment, 'FO_JOBS=2')
    call list_add(environment, 'FO_FC='//join_path(scratch, 'bin/gfortran'))

    call write_lines(join_path(project, 'fpm.toml'), [character(len=64) :: &
        'name = "helper_cache"', '[extra.fo]', 'dispatcher = "test_suite"', &
        'link = "shared"', 'pic = "true"'])
    call write_library(1)
    call write_text(join_path(project, 'test/test_alpha.f90'), '! fo: dispatcher'//nl// &
        'module test_alpha_case'//nl//'use lib, only: value'//nl// &
        'implicit none'//nl//'contains'//nl//'subroutine run_case()'//nl// &
        'integer :: unit'//nl// &
        "open(newunit=unit, file='alpha.receipt', status='replace')"//nl// &
        "write(unit, '(i0)') value()"//nl//'close(unit)'//nl// &
        'end subroutine run_case'//nl//'end module test_alpha_case'//nl)
    call write_text(join_path(project, 'test/test_suite.f90'), 'program test_suite'//nl// &
        'use test_alpha_case, only: alpha => run_case'//nl//'implicit none'//nl// &
        'character(len=64) :: name'//nl//'call get_command_argument(1, name)'//nl// &
        "if (trim(name) /= 'test_alpha') stop 4"//nl//'call alpha()'//nl// &
        'end program test_suite'//nl)

    call fo_test_alpha('cold run')
    call assert_contains(read_text(log), 'test_alpha.f90', 'cold run compiles the case')
    call assert_equal_string(read_text(join_path(project, 'alpha.receipt')), &
        '1'//nl, 'cold run executes the case')

    call fo_test_alpha('repeated run')
    call assert_equal_string(read_text(log), '', 'repeated run compiles nothing')

    call write_library(2)
    call fo_test_alpha('library body edit')
    call assert_contains(read_text(log), 'lib.f90', 'body edit recompiles the library')
    call assert_not_contains(read_text(log), 'test_alpha.f90', &
        'body edit keeps the case module of an unchanged interface')
    call assert_equal_string(read_text(join_path(project, 'alpha.receipt')), &
        '2'//nl, 'dispatched case observes the body edit')

    call remove_tree(scratch)
    call finish_assertions()

contains

    subroutine write_library(answer)
        integer, intent(in) :: answer
        character(len=16) :: text

        write (text, '(i0)') answer
        call write_text(join_path(project, 'src/lib.f90'), 'module lib'//nl// &
            'implicit none'//nl//'integer, parameter :: first = 1, &'//nl// &
            '    submodule_count = 2'//nl//'contains'//nl// &
            'integer function value()'//nl//'value = '//trim(text)//nl// &
            'end function value'//nl//'end module lib'//nl)
    end subroutine write_library

    subroutine fo_test_alpha(label)
        character(len=*), intent(in) :: label
        type(string_list_t) :: args

        call list_add(args, 'test')
        call list_add(args, 'test_alpha')
        call write_text(log, '')
        call run_fo(driver, args, project, join_path(scratch, 'cache'), result, &
            environment, 120000)
        call assert_equal_integer(result%exit_code, 0, &
            label//': '//result%stdout//result%stderr)
    end subroutine fo_test_alpha

end program test_dispatcher_helper_cache_cli
