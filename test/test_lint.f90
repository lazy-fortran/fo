program test_lint
    !! `fo lint` reports unused imports of the chosen files, and `--fix` takes
    !! them out. fortcheck tests which imports are unused.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, make_directory, join_path, write_text, &
        read_text, assert_true, assert_equal_integer, assert_contains, &
        assert_not_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(len=*), parameter :: VALUES = 'module values'//nl// &
        '    implicit none'//nl// &
        '    integer, parameter :: a = 1, b = 2, c = 3, d = 4'//nl// &
        '    interface operator(.plus.)'//nl// &
        '        procedure join'//nl// &
        '    end interface'//nl// &
        'contains'//nl// &
        '    elemental logical function join(x, y)'//nl// &
        '        logical, intent(in) :: x, y'//nl// &
        '        join = x .or. y'//nl// &
        '    end function join'//nl// &
        'end module values'//nl
    character(:), allocatable :: driver, scratch, project, cache
    type(process_result_t) :: result

    call resolve_driver(driver)
    call make_scratch('fo-lint', scratch)
    cache = join_path(scratch, 'cache')
    call test_chosen_files()
    call test_generated_files()
    call test_macro_in_include()
    call test_fix()
    call test_fix_with_error()
    call finish_assertions()

contains

    subroutine new_project(name)
        character(len=*), intent(in) :: name

        project = join_path(scratch, name)
        call make_directory(join_path(project, 'src'))
        call write_text(join_path(project, 'fpm.toml'), 'name = "'//name//'"'//nl)
        call write_text(join_path(project, 'src/values.f90'), VALUES)
    end subroutine new_project

    function unused(name) result(text)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text

        text = 'subroutine '//name//'()'//nl//'    use values, only: a, &'//nl// &
            '        b'//nl//'    implicit none'//nl//'    print *, a'//nl// &
            'end subroutine '//name//nl
    end function unused

    subroutine test_chosen_files()
        call new_project('chosen')
        call write_text(join_path(project, 'src/first.f90'), unused('first'))
        call write_text(join_path(project, 'src/second.f90'), unused('second'))
        call lint(' ')
        call assert_equal_integer(result%exit_code, 1, 'an unused import fails')
        call assert_contains(result%stdout, 'src/first.f90:3:9: unused import b'//nl, &
            'a name on a continued line')
        call assert_contains(result%stdout, 'src/second.f90:3:9: unused import b'//nl, &
            'the second file')
        call assert_contains(result%stdout, '2 unused import(s)', 'their number')
        call lint('src/second.f90')
        call assert_not_contains(result%stdout, 'first.f90', 'a file that is not chosen')
        call assert_contains(result%stdout, 'src/second.f90:3:9: unused import b'//nl, &
            'the chosen file')
    end subroutine test_chosen_files

    subroutine test_generated_files()
        character(len=*), parameter :: folders(3) = [character(len=40) :: &
            'build/generated', '_skbuild/linux/src', &
            'pybuild/CMakeFiles/target.dir/src']
        integer :: i

        call new_project('generated')
        do i = 1, size(folders)
            call make_directory(join_path(project, trim(folders(i))))
            call write_text(join_path(project, trim(folders(i))//'/s.f90'), unused('s'))
        end do
        call make_directory(join_path(project, 'tools/other'))
        call write_text(join_path(project, 'tools/other/fpm.toml'), 'name = "other"'//nl)
        call write_text(join_path(project, 'tools/other/s.f90'), unused('s'))
        call lint(' ')
        call assert_not_contains(result%stdout, 'unused import', &
            'generated files and other projects')
    end subroutine test_generated_files

    subroutine test_macro_in_include()
        !! The included file stands in a folder further up.
        call new_project('macro')
        call make_directory(join_path(project, 'src/base'))
        call write_text(join_path(project, 'src/defines.FPP'), &
            '#define SHOW IF(a > 0) WRITE'//nl)
        call write_text(join_path(project, 'src/base/m.F90'), &
            'subroutine s()'//nl//'    use values, only: a'//nl// &
            '    implicit none'//nl//'#include "defines.FPP"'//nl// &
            '    SHOW(*, *) "hello"'//nl//'end subroutine s'//nl)
        call write_text(join_path(project, 'src/first.f90'), unused('first'))
        call lint(' ')
        call assert_not_contains(result%stdout, 'unused import a', &
            'a name in a macro of an included file')
        call assert_contains(result%stdout, 'src/first.f90:3:9: unused import b', &
            'the other files are checked')
    end subroutine test_macro_in_include

    subroutine test_fix()
        character(len=*), parameter :: name = 'src/s.f90'

        call new_project('fix')
        call write_text(join_path(project, name), &
            'subroutine s(x)'//nl// &
            '    use iso_fortran_env, only: int32, real64, error_unit'//nl// &
            '    use values, only: a, b, & ! kept'//nl// &
            '        c, &'//nl// &
            '        q => d'//nl// &
            '    use values, only: &'//nl// &
            '        operator(.plus.)'//nl// &
            '    use, intrinsic :: iso_c_binding, only: c_int, c_long,&'//nl// &
            '    & c_char'//nl// &
            '    implicit none'//nl// &
            '    real(real64), intent(out) :: x'//nl// &
            '    ! '//repeat('w', 1500)//nl// &
            '    x = b + 1_c_long'//nl// &
            'end subroutine s')
        call lint('--fix')
        call assert_equal_integer(result%exit_code, 0, 'fix')
        call assert_contains(result%stdout, '8 unused import(s) removed', 'their number')
        call assert_true(read_text(join_path(project, name)) == &
            'subroutine s(x)'//nl// &
            '    use iso_fortran_env, only: real64'//nl// &
            '    use values, only: b ! kept'//nl// &
            '    use, intrinsic :: iso_c_binding, only: c_long'//nl// &
            '    implicit none'//nl// &
            '    real(real64), intent(out) :: x'//nl// &
            '    ! '//repeat('w', 1500)//nl// &
            '    x = b + 1_c_long'//nl// &
            'end subroutine s', 'the text without the names')
    end subroutine test_fix

    subroutine test_fix_with_error()
        call new_project('error')
        call write_text(join_path(project, 'src/first.f90'), unused('first'))
        call write_text(join_path(project, 'src/wrong.f90'), &
            'subroutine wrong()'//nl//'    implicit none'//nl//'    x = 1'//nl// &
            'end subroutine wrong'//nl)
        call lint('--fix')
        call assert_contains(result%stdout, '1 unused import(s) removed', &
            'fix with an error elsewhere')
    end subroutine test_fix_with_error

    subroutine lint(argument)
        character(len=*), intent(in) :: argument
        type(string_list_t) :: arguments

        call list_add(arguments, 'lint')
        call list_add(arguments, '--no-safety')
        if (argument /= ' ') call list_add(arguments, argument)
        call run_fo(driver, arguments, project, cache, result)
    end subroutine lint

end program test_lint
