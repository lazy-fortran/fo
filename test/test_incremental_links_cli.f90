program test_incremental_links_cli
    !! What an edit makes fo compile and link again, counted by wrappers around
    !! gfortran and gcc:
    !!  - an edited library module links only the programs that contain it, and
    !!    they run the new code;
    !!  - a member that an edit brings into a program counts from then on;
    !!  - a program is found in the cache by its members, whatever else is in
    !!    the library;
    !!  - a C source is compiled when it, its header or its object changed;
    !!  - a program with an executable stack is linked and runs;
    !!  - a `use` of a module whose source was removed is an error.
    use fo_fs, only: fs_find_executable
    use fo_test_harness, only: process_result_t, string_list_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_text, remove_tree, set_mode
    use fo_test_harness, only: read_text, remove_path
    use fo_test_harness, only: assert_true, assert_equal_integer, assert_equal_string
    use fo_test_harness, only: assert_contains, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=1), parameter :: nl = achar(10)
    character(:), allocatable :: driver, scratch, project, cache, log
    character(len=4096) :: fortran, c_compiler
    type(string_list_t) :: environment, args
    type(process_result_t) :: result
    logical :: located

    call resolve_driver(driver)
    call make_scratch('fo-incremental-links', scratch)
    project = join_path(scratch, 'project')
    cache = join_path(scratch, 'cache')
    log = join_path(scratch, 'actions.log')
    call fs_find_executable('gfortran', fortran, located)
    call assert_true(located, 'gfortran is installed')
    call fs_find_executable('gcc', c_compiler, located)
    call assert_true(located, 'gcc is installed')
    call write_wrapper(join_path(scratch, 'bin/gfortran'), trim(fortran))
    call write_wrapper(join_path(scratch, 'bin/gcc'), trim(c_compiler))
    call list_add(environment, 'FO_JOBS=2')
    call list_add(environment, 'FO_FC='//join_path(scratch, 'bin/gfortran'))
    call list_add(environment, 'PATH='//join_path(scratch, 'bin')//':'//path_variable())
    call list_add(args, 'test')

    call write_text(join_path(project, 'fpm.toml'), 'name = "links"'//nl)
    call write_module('one', '1')
    call write_module('two', '2')
    call write_module('three', '3')
    call write_test('one', '1')
    call write_test('two', '2')
    call write_text(join_path(project, 'src/value.h'), '#define VALUE 7'//nl)
    call write_text(join_path(project, 'src/seven.c'), '#include "value.h"'//nl// &
        'int seven(void) { return VALUE; }'//nl)
    call write_text(join_path(project, 'src/other.c'), 'int other(void) { return 0; }'//nl)
    call write_seven_test('7')
    call write_text(join_path(project, 'test/test_nested.f90'), &
        'program test_nested'//nl//'    implicit none'//nl//'    integer :: total'//nl// &
        '    total = 0'//nl//'    call apply(add)'//nl// &
        '    if (total /= 5) error stop ''nested'''//nl//'contains'//nl// &
        '    subroutine add(n)'//nl//'        integer, intent(in) :: n'//nl// &
        '        total = total + n'//nl//'    end subroutine add'//nl// &
        '    subroutine apply(action)'//nl//'        interface'//nl// &
        '            subroutine action(n)'//nl//'                integer, intent(in) :: n'// &
        nl//'            end subroutine action'//nl//'        end interface'//nl// &
        '        call action(5)'//nl//'    end subroutine apply'//nl//'end program'//nl)

    call run('4 pass')
    call assert_equal_integer(lines_with('compile '), 9, 'the first run compiles all: '// &
        read_text(log))

    ! three is in no program, one only in its own test.
    call write_module('three', '4')
    call run('')
    call assert_equal_string(linked(), '', 'an unused member links no program')
    call write_module('one', '10')
    call write_test('one', '10')
    call run('4 pass')
    call assert_equal_string(linked(), 'test_one ', 'only the test of one is linked')
    call write_module('one', '11')
    call run('1 FAIL')
    call assert_contains(result%stdout//result%stderr, 'wrong value of one', &
        'and runs the edited body')
    call assert_equal_string(linked(), 'test_one ', 'after a body edit, too')

    ! one now calls two: from here on two belongs to both programs.
    call write_text(join_path(project, 'src/one.f90'), 'module one'//nl// &
        '    implicit none'//nl//'contains'//nl//'    integer function value_one()'//nl// &
        '        use two, only: value_two'//nl//'        value_one = 8 + value_two()'// &
        nl//'    end function'//nl//'end module'//nl)
    call run('4 pass')
    call write_module('two', '3')
    call run('2 FAIL')
    call assert_equal_string(linked(), 'test_one test_two ', &
        'an edit of two links both programs that contain it')
    call write_module('two', '2')
    call run('')

    call remove_path(join_path(project, 'build/fo/test/test_two'))
    call write_module('three', '5')
    call run('')
    call assert_equal_string(linked(), '', 'a missing program comes from the cache')

    ! A new checkout with a library that was never built before.
    call remove_tree(join_path(project, 'build'))
    call write_module('three', '7')
    call run('')
    call assert_equal_string(linked(), '', 'its programs come from the cache as well')
    call write_module('three', '8')
    call run('')
    call assert_equal_string(linked(), '', 'and stay after an edit of an unused member')
    call write_module('one', '12')
    call write_test('one', '12')
    call run('4 pass')
    call assert_equal_string(linked(), 'test_one ', 'not after an edit of a used one')

    call write_module('three', '6')
    call run('')
    call assert_equal_integer(lines_with('compile '), 1, 'no C source is compiled again: '// &
        read_text(log))
    call write_text(join_path(project, 'src/value.h'), '#define VALUE 9'//nl)
    call write_seven_test('9')
    call run('4 pass')
    call assert_contains(read_text(log), 'seven.c', 'a header edit compiles its includer')
    call assert_equal_integer(lines_with('other.c'), 0, 'and no other C source')

    call write_text(join_path(project, 'src/user.f90'), 'module user'//nl// &
        '    use three, only: value_three'//nl//'    implicit none'//nl//'end module'//nl)
    call run('')
    call remove_path(join_path(project, 'src/three.f90'))
    call run('build failed')

    call remove_tree(scratch)
    call finish_assertions()

contains

    function path_variable() result(value)
        character(:), allocatable :: value
        integer :: length

        call get_environment_variable('PATH', length=length)
        allocate (character(len=length) :: value)
        call get_environment_variable('PATH', value)
    end function path_variable

    subroutine write_wrapper(path, compiler)
        !! Logs `compile SOURCE` and `link OUTPUT`; fo links below a private
        !! folder, so the program's object names the link.
        character(len=*), intent(in) :: path, compiler

        call write_text(path, '#!/bin/sh'//nl//'c=; s=; o='//nl// &
            'for a in "$@"; do case "$a" in *fo_cap_*|-print*|-dump*|-E|-v|--version)'// &
            ' exec "'//compiler//'" "$@";; -c) c=1;; *.f90|*.c) s=${a##*/};;'// &
            ' *test_*.f90.o) o=${a##*test_}; o=${o%.f90.o};; esac; done'//nl// &
            'if [ -n "$c" ] && [ -n "$s" ]; then echo "compile $s"; elif [ -z "$c" ] && [ -n "$o" ]; then'// &
            ' echo "link $o"; fi >> "'//log//'"'//nl// &
            'exec "'//compiler//'" "$@"'//nl)
        call set_mode(path, int(o'755'))
    end subroutine write_wrapper

    subroutine write_module(name, value)
        character(len=*), intent(in) :: name, value

        call write_text(join_path(project, 'src/'//name//'.f90'), 'module '//name//nl// &
            '    implicit none'//nl//'contains'//nl//'    integer function value_'//name// &
            '()'//nl//'        value_'//name//' = '//value//nl//'    end function'//nl// &
            'end module'//nl)
    end subroutine write_module

    subroutine write_test(name, value)
        character(len=*), intent(in) :: name, value

        call write_text(join_path(project, 'test/test_'//name//'.f90'), &
            'program test_'//name//nl//'    use '//name//', only: value_'//name//nl// &
            '    implicit none'//nl//'    if (value_'//name//'() /= '//value// &
            ') error stop ''wrong value of '//name//''''//nl//'end program'//nl)
    end subroutine write_test

    subroutine write_seven_test(value)
        character(len=*), intent(in) :: value

        call write_text(join_path(project, 'test/test_seven.f90'), &
            'program test_seven'//nl//'    use iso_c_binding, only: c_int'//nl// &
            '    implicit none'//nl//'    interface'//nl// &
            '        integer(c_int) function seven() bind(c)'//nl// &
            '            import :: c_int'//nl//'        end function'//nl// &
            '    end interface'//nl//'    if (seven() /= '//value//') error stop'//nl// &
            'end program'//nl)
    end subroutine write_seven_test

    subroutine run(expected)
        character(len=*), intent(in) :: expected

        call write_text(log, '')
        call run_fo(driver, args, project, cache, result, environment, 120000)
        if (index(expected, 'FAIL') + index(expected, 'failed') == 0) call assert_equal_integer(result%exit_code, 0, &
            'fo test: '//result%stdout//result%stderr)
        call assert_contains(result%stdout//result%stderr, expected, &
            expected//' among the verdicts of fo test: '//result%stdout//result%stderr)
    end subroutine run

    integer function lines_with(word) result(n)
        character(len=*), intent(in) :: word
        character(:), allocatable :: text
        integer :: at, step

        text = read_text(log)
        n = 0
        at = 1
        do
            step = index(text(at:), word)
            if (step == 0) return
            n = n + 1
            at = at + step + len(word) - 1
        end do
    end function lines_with

    function linked() result(names)
        !! The linked test programs in the order of the alphabet, once each.
        character(:), allocatable :: names
        character(len=6), parameter :: known(4) = ['nested', 'one   ', 'seven ', 'two   ']
        integer :: i

        names = ''
        do i = 1, size(known)
            if (lines_with('link '//trim(known(i))//nl) > 0) &
                names = names//'test_'//trim(known(i))//' '
        end do
    end function linked

end program test_incremental_links_cli
