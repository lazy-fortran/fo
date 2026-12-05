program test_fmt
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_format, only: format_lines, MAX_LINE_LEN
    implicit none

    integer :: n_pass, n_fail

    n_pass = 0
    n_fail = 0

    call test_module_indent()
    call test_subroutine_indent()
    call test_if_then_else_indent()
    call test_do_loop_indent()
    call test_select_case_indent()
    call test_contains_dual()
    call test_one_line_if()
    call test_semicolon_blocks()
    call test_continuation_line()
    call test_multiline_if_then()
    call test_comment_only_line()
    call test_preprocessor_passthrough()
    call test_empty_line_preserved()
    call test_nested_blocks()
    call test_where_block()
    call test_procedure_words_in_assignments()
    call test_procedure_keyword_after_embedded_suffix()
    call test_continued_character_literals()
    call test_named_constructs()
    call test_construct_words_as_names()
    call test_then_suffix_in_name()
    call test_derived_type_forms()
    call test_continuation_offsets()
    call test_block_head_continuations()
    call test_statement_labels()
    call test_inline_comment_gap()

    write (output_unit, '(a,i0,a,i0,a)') 'fmt: ', n_pass, ' pass, ', n_fail, ' fail'
    if (n_fail > 0) stop 1

contains

    subroutine test_continued_character_literals()
        character(len=MAX_LINE_LEN) :: inp(9), out(9)
        character(len=1), parameter :: quotes(2) = ["'", '"']
        integer :: i, n_out

        do i = 1, size(quotes)
            inp(1) = 'program literal_probe'
            inp(2) = 'implicit none'
            inp(3) = 'character(len=80) :: text'
            inp(4) = 'text = '//quotes(i)//'left &'
            inp(5) = '! between literal segments'
            inp(6) = ''
            inp(7) = '&right!tail'//quotes(i)
            inp(8) = "print '(a)', trim(text)"
            inp(9) = 'end program literal_probe'
            call fmt(inp, size(inp), out, n_out)
            call assert(trim(out(7)) == '        '//trim(inp(7)), &
                'continued literal preserves exclamation mark and indentation')
            call assert(trim(out(8)) == '    '//trim(inp(8)), &
                'continued literal leaves following statement at one level')
            inp = out
            call fmt(inp, size(inp), out, n_out)
            call assert(all(inp == out), 'continued literal formatting is idempotent')
        end do
    end subroutine test_continued_character_literals

    subroutine test_procedure_words_in_assignments()
        character(len=MAX_LINE_LEN) :: inp(6), out(6)
        character(len=32), parameter :: names(20) = [character(len=32) :: &
            'function', 'subroutine', 'helper_function', 'helper_subroutine', &
            'myfunction', 'mysubroutine', 'a_function', 'a_subroutine', &
            'value1function', 'value1subroutine', 'function_count', &
            'subroutine_count', 'FUNCTION', 'SUBROUTINE', 'helper_FUNCTION', &
            'helper_SUBROUTINE', 'prefix2_function', 'prefix2_subroutine', &
            'xfunction', 'xsubroutine']
        integer :: i, n_out

        do i = 1, size(names)
            inp(1) = 'program assignment_probe'
            inp(2) = 'implicit none'
            inp(3) = 'integer :: '//trim(names(i))
            inp(4) = trim(names(i))//' = 7'
            inp(5) = 'print *, '//trim(names(i))
            inp(6) = 'end program assignment_probe'
            call fmt(inp, size(inp), out, n_out)
            call assert(trim(out(5)) == '    '//trim(inp(5)), &
                'procedure-word assignment leaves following statement at one level: '// &
                trim(names(i)))
            call assert(trim(out(6)) == trim(inp(6)), &
                'procedure-word assignment closes program at column 1: '//trim(names(i)))
            inp = out
            call fmt(inp, size(inp), out, n_out)
            call assert(all(inp == out), &
                'procedure-word assignment formatting is idempotent: '//trim(names(i)))
        end do
    end subroutine test_procedure_words_in_assignments

    subroutine test_procedure_keyword_after_embedded_suffix()
        character(len=MAX_LINE_LEN) :: inp(8), out(8)
        integer :: n_out

        inp(1) = 'program typed_function_probe'
        inp(2) = 'integer, parameter :: kind_function = 4'
        inp(3) = 'contains'
        inp(4) = 'real(kind=kind_function ) function answer()'
        inp(5) = 'answer = 7.0'
        inp(6) = 'end function answer'
        inp(7) = ''
        inp(8) = 'end program typed_function_probe'
        call fmt(inp, size(inp), out, n_out)
        call assert(trim(out(4)) == '    '//trim(inp(4)), &
            'typed function header starts at the internal procedure level')
        call assert(trim(out(5)) == '        '//trim(inp(5)), &
            'embedded suffix before real keyword does not hide the function body')
        call assert(trim(out(6)) == '    '//trim(inp(6)), &
            'typed function closes at its header level')
        call assert(trim(out(8)) == trim(inp(8)), &
            'typed function leaves program closing at column 1')
    end subroutine test_procedure_keyword_after_embedded_suffix

    subroutine test_construct_words_as_names()
        character(len=16), parameter :: names(21) = [character(len=16) :: &
            'block', 'associate', 'select', 'do', 'if', 'where', 'forall', &
            'critical', 'type', 'interface', 'enum', 'else', 'case', &
            'contains', 'module', 'program', 'endif', 'enddo', 'BLOCK', &
            'elseif_count', 'elsewhere']
        character(len=MAX_LINE_LEN) :: inp(9), out(9)
        integer :: i, n_out

        do i = 1, size(names)
            inp(1) = 'program name_probe'
            inp(2) = 'implicit none'
            inp(3) = 'real :: '//trim(names(i))//'(3)'
            inp(4) = trim(names(i))//' = 1.0'
            inp(5) = trim(names(i))//'(2) = 2.0'
            inp(6) = trim(names(i))//' % x = 3.0'
            inp(7) = trim(names(i))//' => null()'
            inp(8) = 'print *, '//trim(names(i))
            inp(9) = 'end program name_probe'
            call fmt(inp, size(inp), out, n_out)
            call assert(trim(out(5)) == '    '//trim(inp(5)), &
                'construct word as variable keeps indent: '//trim(names(i)))
            call assert(trim(out(8)) == '    '//trim(inp(8)), &
                'construct word as variable leaves later lines: '//trim(names(i)))
            call assert(trim(out(9)) == trim(inp(9)), &
                'construct word as variable closes program at column 1: '// &
                trim(names(i)))
        end do
    end subroutine test_construct_words_as_names

    subroutine test_then_suffix_in_name()
        character(len=MAX_LINE_LEN) :: inp(4), out(4)
        integer :: n_out

        inp(1) = 'program then_probe'
        inp(2) = 'if (x > 0) y = athen'
        inp(3) = 'print *, y'
        inp(4) = 'end program then_probe'
        call fmt(inp, size(inp), out, n_out)
        call assert(trim(out(3)) == '    print *, y', &
            'single-line if ending in a name ending with then opens no block')
    end subroutine test_then_suffix_in_name

    subroutine test_derived_type_forms()
        character(len=48), parameter :: expected(22) = [character(len=48) :: &
            'module type_probe', &
            '    type point', &
            '        real :: x', &
            '    end type point', &
            '    type, extends(point) :: point3', &
            '        real :: z', &
            '    end type point3', &
            '    type (point) :: origin', &
            'contains', &
            '    type(point) function shifted(p)', &
            '        class(point), intent(in) :: p', &
            '        select type (p)', &
            '        type is (point3)', &
            '            shifted%x = p%z', &
            '        class is (point)', &
            '            shifted%x = p%x', &
            '        class default', &
            '            shifted%x = 0', &
            '        end select', &
            '        if (shifted%x > 0) shifted%x = athen', &
            '    end function shifted', &
            'end module type_probe']
        character(len=MAX_LINE_LEN) :: inp(size(expected)), out(size(expected))
        integer :: i, n_out

        do i = 1, size(expected)
            inp(i) = adjustl(expected(i))
        end do
        call fmt(inp, size(inp), out, n_out)
        do i = 1, size(expected)
            call assert(trim(out(i)) == trim(expected(i)), &
                'derived type forms: '//trim(expected(i)))
        end do
        call fmt(expected, size(expected), out, n_out)
        do i = 1, size(expected)
            call assert(trim(out(i)) == trim(expected(i)), &
                'derived type forms are a fixed point: '//trim(expected(i)))
        end do
    end subroutine test_derived_type_forms

    subroutine test_continuation_offsets()
        character(len=48), parameter :: expected(7) = [character(len=48) :: &
            'module offset_probe', &
            '    integer, parameter :: v(2) = [ &', &
            '        f(1, &', &
            '            2), &', &
            '        f(3, &', &
            '              4)]', &
            'end module offset_probe']
        character(len=MAX_LINE_LEN) :: inp(size(expected)), out(size(expected))
        integer :: n_out

        call fmt(expected, size(expected), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'nested and aligned continuation lines keep their offsets')
        inp = expected
        inp(2) = adjustl(expected(2))
        inp(3) = '    f(1, &'
        inp(4) = '        2), &'
        inp(5) = '    f(3, &'
        inp(6) = '          4)]'
        call fmt(inp, size(inp), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'continuation lines move with their re-indented statement')
        inp(3) = 'f(1, &'
        call fmt(inp, size(inp), out, n_out)
        call assert(trim(out(3)) == '        f(1, &', &
            'a continuation line is at least one level deeper than its statement')
    end subroutine test_continuation_offsets

    subroutine test_block_head_continuations()
        character(len=48), parameter :: expected(13) = [character(len=48) :: &
            'module head_probe', &
            'contains', &
            '    integer function f(a) &', &
            '        bind(C, name="f")', &
            '        if (a > 0) then', &
            '        else if (a < 0 .and. &', &
            '            a > -9) then', &
            '        end if', &
            '        select case (a)', &
            '        case (1, 2, &', &
            '              3)', &
            '        end select', &
            '    end function f']
        character(len=MAX_LINE_LEN) :: out(size(expected))
        integer :: n_out

        call fmt(expected, size(expected), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'block heads continue one level deeper, like other statements')
    end subroutine test_block_head_continuations

    subroutine test_statement_labels()
        character(len=48), parameter :: expected(9) = [character(len=48) :: &
            'subroutine label_probe(x)', &
            '    if (x > 0) go to 800', &
            '    do', &
            '800     call g(x, &', &
            '            x)', &
            '    end do', &
            '20  if (x > 1) then', &
            '        x = 1', &
            '    end if']
        character(len=MAX_LINE_LEN) :: inp(size(expected)), out(size(expected))
        integer :: n_out

        call fmt(expected, size(expected), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'labels stay in column 1 and labelled statements keep their indent')
        inp = expected
        inp(4) = '        800     call g(x, &'
        inp(5) = '                    x)'
        inp(7) = '    20 if (x > 1) then'
        call fmt(inp, size(inp), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'indented labels move to column 1 with their continuations')
    end subroutine test_statement_labels

    subroutine test_inline_comment_gap()
        character(len=48), parameter :: expected(4) = [character(len=48) :: &
            'type :: comment_probe', &
            '    integer :: jobs = 0  !! aligned', &
            '    integer :: n = 0 ! single', &
            'end type comment_probe']
        character(len=MAX_LINE_LEN) :: out(size(expected))
        integer :: n_out

        call fmt(expected, size(expected), out, n_out)
        call assert(all(out(:n_out) == expected), &
            'the blanks before an inline comment are kept')
    end subroutine test_inline_comment_gap

    subroutine assert(cond, msg)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: msg
        if (cond) then
            n_pass = n_pass + 1
        else
            n_fail = n_fail + 1
            write (error_unit, '(a,a)') 'FAIL: ', msg
        end if
    end subroutine assert

    subroutine fmt(lines_in, n, lines_out, n_out)
        integer, intent(in) :: n
        character(len=*), intent(in) :: lines_in(n)
        character(len=MAX_LINE_LEN), intent(out) :: lines_out(n)
        integer, intent(out) :: n_out

        character(len=MAX_LINE_LEN) :: buf(n)
        integer :: i

        do i = 1, n
            buf(i) = lines_in(i)
        end do
        call format_lines(buf, n, lines_out, n_out)
    end subroutine fmt

    subroutine test_module_indent()
        character(len=MAX_LINE_LEN) :: out(10)
        integer :: n_out
        character(len=64) :: inp(4)
        inp(1) = 'module foo'
        inp(2) = 'implicit none'
        inp(3) = 'contains'
        inp(4) = 'end module foo'
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(1)) == 'module foo', 'module: header not indented')
        call assert(trim(out(2)) == '    implicit none', 'module: body indented')
        call assert(trim(out(3)) == 'contains', 'module: contains at level 0')
        call assert(trim(out(4)) == 'end module foo', 'module: end not indented')
    end subroutine test_module_indent

    subroutine test_subroutine_indent()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(6)
        inp(1) = 'subroutine foo(x)'
        inp(2) = 'integer, intent(in) :: x'
        inp(3) = 'implicit none'
        inp(4) = 'x = 1'
        inp(5) = 'end subroutine foo'
        inp(6) = ''
        call fmt(inp, 6, out, n_out)
        call assert(trim(out(1)) == 'subroutine foo(x)', 'sub: header at 0')
        call assert(trim(out(2)) == '    integer, intent(in) :: x', 'sub: decl indented')
        call assert(trim(out(5)) == 'end subroutine foo', 'sub: end at 0')
    end subroutine test_subroutine_indent

    subroutine test_if_then_else_indent()
        character(len=MAX_LINE_LEN) :: out(8)
        integer :: n_out
        character(len=64) :: inp(8)
        inp(1) = 'if (x > 0) then'
        inp(2) = 'y = 1'
        inp(3) = 'else if (x < 0) then'
        inp(4) = 'y = -1'
        inp(5) = 'else'
        inp(6) = 'y = 0'
        inp(7) = 'end if'
        inp(8) = ''
        call fmt(inp, 8, out, n_out)
        call assert(trim(out(1)) == 'if (x > 0) then', 'if: header at 0')
        call assert(trim(out(2)) == '    y = 1', 'if: body indented')
        call assert(trim(out(3)) == 'else if (x < 0) then', 'else if: at 0')
        call assert(trim(out(4)) == '    y = -1', 'else if body indented')
        call assert(trim(out(5)) == 'else', 'else: at 0')
        call assert(trim(out(6)) == '    y = 0', 'else body indented')
        call assert(trim(out(7)) == 'end if', 'end if: at 0')
    end subroutine test_if_then_else_indent

    subroutine test_do_loop_indent()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(4)
        inp(1) = 'do i = 1, n'
        inp(2) = 'x(i) = 0'
        inp(3) = 'end do'
        inp(4) = ''
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(1)) == 'do i = 1, n', 'do: header at 0')
        call assert(trim(out(2)) == '    x(i) = 0', 'do: body indented')
        call assert(trim(out(3)) == 'end do', 'do: end at 0')
    end subroutine test_do_loop_indent

    subroutine test_select_case_indent()
        character(len=MAX_LINE_LEN) :: out(10)
        integer :: n_out
        character(len=64) :: inp(8)
        inp(1) = 'select case (flag)'
        inp(2) = 'case (1)'
        inp(3) = 'x = 1'
        inp(4) = 'case default'
        inp(5) = 'x = 0'
        inp(6) = 'end select'
        inp(7) = ''
        inp(8) = ''
        call fmt(inp, 8, out, n_out)
        call assert(trim(out(1)) == 'select case (flag)', 'select: at 0')
        call assert(trim(out(2)) == 'case (1)', 'case: at 0')
        call assert(trim(out(3)) == '    x = 1', 'case body indented')
        call assert(trim(out(4)) == 'case default', 'case default: at 0')
        call assert(trim(out(5)) == '    x = 0', 'case default body indented')
        call assert(trim(out(6)) == 'end select', 'end select: at 0')
    end subroutine test_select_case_indent

    subroutine test_contains_dual()
        character(len=MAX_LINE_LEN) :: out(8)
        integer :: n_out
        character(len=64) :: inp(6)
        inp(1) = 'module m'
        inp(2) = 'implicit none'
        inp(3) = 'contains'
        inp(4) = 'subroutine foo()'
        inp(5) = 'end subroutine foo'
        inp(6) = 'end module m'
        call fmt(inp, 6, out, n_out)
        call assert(trim(out(1)) == 'module m', 'contains: module at 0')
        call assert(trim(out(2)) == '    implicit none', 'contains: body indented')
        call assert(trim(out(3)) == 'contains', 'contains: at 0')
        call assert(trim(out(4)) == '    subroutine foo()', 'contains: sub indented')
        call assert(trim(out(5)) == '    end subroutine foo', 'contains: end sub indented')
        call assert(trim(out(6)) == 'end module m', 'contains: end module at 0')
    end subroutine test_contains_dual

    subroutine test_one_line_if()
        character(len=MAX_LINE_LEN) :: out(4)
        integer :: n_out
        character(len=64) :: inp(3)
        inp(1) = 'do i = 1, n'
        inp(2) = 'if (x > 0) y = 1'
        inp(3) = 'end do'
        call fmt(inp, 3, out, n_out)
        call assert(trim(out(2)) == '    if (x > 0) y = 1', 'one-line if: indented, no extra indent')
        call assert(trim(out(3)) == 'end do', 'one-line if: end do at 0')
    end subroutine test_one_line_if

    subroutine test_semicolon_blocks()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(6)
        inp(1) = 'module m'
        inp(2) = 'interface s; module procedure f; end interface'
        inp(3) = 'contains'
        inp(4) = 'do i = 1, n; x = i'
        inp(5) = 'end do; y = 1'
        inp(6) = 'end module m'
        call fmt(inp, 6, out, n_out)
        call assert(trim(out(2)) == '    interface s; module procedure f; end interface', &
            'semicolon: one-line interface indented once')
        call assert(trim(out(3)) == 'contains', 'semicolon: interface closed on its line')
        call assert(trim(out(4)) == '    do i = 1, n; x = i', 'semicolon: do opens after line')
        call assert(trim(out(5)) == '    end do; y = 1', 'semicolon: end do closes before line')
        call assert(trim(out(6)) == 'end module m', 'semicolon: end module at 0')
    end subroutine test_semicolon_blocks

    subroutine test_continuation_line()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(4)
        inp(1) = 'subroutine foo()'
        inp(2) = 'x = a + &'
        inp(3) = 'b'
        inp(4) = 'end subroutine foo'
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(2)) == '    x = a + &', 'continuation: first line indented')
        call assert(trim(out(3)) == '        b', 'continuation: second line double-indented')
        call assert(trim(out(4)) == 'end subroutine foo', 'continuation: end at 0')
    end subroutine test_continuation_line

    subroutine test_multiline_if_then()
        !! An `if (...) then` whose `then` is pushed onto a continuation line
        !! must still open the block: the body indents and code after `end if`
        !! stays at the block's level (no -1 drift). An `else if` head that
        !! already opened must not be opened a second time.
        character(len=MAX_LINE_LEN) :: out(11)
        integer :: n_out
        character(len=64) :: inp(11)
        inp(1) = 'subroutine s(a, b, c)'
        inp(2) = 'if (a .and. &'
        inp(3) = 'b) then'
        inp(4) = 'x = 1'
        inp(5) = 'else if (b .and. &'
        inp(6) = 'c) then'
        inp(7) = 'x = 2'
        inp(8) = 'end if'
        inp(9) = 'y = 3'
        inp(10) = 'end subroutine s'
        inp(11) = ''
        call fmt(inp, 11, out, n_out)
        call assert(trim(out(3)) == '        b) then', 'mlif: head continuation +1')
        call assert(trim(out(4)) == '        x = 1', 'mlif: if body indented')
        call assert(trim(out(5)) == '    else if (b .and. &', 'mlif: else if at block level')
        call assert(trim(out(7)) == '        x = 2', 'mlif: else-if body indented')
        call assert(trim(out(8)) == '    end if', 'mlif: end if aligned')
        call assert(trim(out(9)) == '    y = 3', 'mlif: no drift after end if')
        call assert(trim(out(10)) == 'end subroutine s', 'mlif: end subroutine at 0')
    end subroutine test_multiline_if_then

    subroutine test_named_constructs()
        character(len=MAX_LINE_LEN) :: out(18)
        integer :: n_out
        character(len=64) :: inp(18)
        inp(1) = 'subroutine s(n, x)'
        inp(2) = 'outer: if (n > 0) then'
        inp(3) = 'inner: do i = 1, n'
        inp(4) = 'if (x(i) > 2) cycle inner'
        inp(5) = 'end do inner'
        inp(6) = 'else if (n < 0) then outer'
        inp(7) = 'x = 1'
        inp(8) = 'else outer'
        inp(9) = 'x = 2'
        inp(10) = 'end if outer'
        inp(11) = 'sel: select case (n)'
        inp(12) = 'case (1) sel'
        inp(13) = 'x(1) = 0'
        inp(14) = 'end select sel'
        inp(15) = 'integer :: a, b'
        inp(16) = 'y(1:2) = 0'
        inp(17) = 'end subroutine s'
        inp(18) = ''
        call fmt(inp, 18, out, n_out)
        call assert(trim(out(3)) == '        inner: do i = 1, n', 'named: do in named if')
        call assert(trim(out(4)) == '            if (x(i) > 2) cycle inner', 'named: do body')
        call assert(trim(out(5)) == '        end do inner', 'named: end do name')
        call assert(trim(out(6)) == '    else if (n < 0) then outer', 'named: else if')
        call assert(trim(out(7)) == '        x = 1', 'named: else if body')
        call assert(trim(out(10)) == '    end if outer', 'named: end if aligned')
        call assert(trim(out(11)) == '    sel: select case (n)', 'named: no drift')
        call assert(trim(out(12)) == '    case (1) sel', 'named: case at select level')
        call assert(trim(out(13)) == '        x(1) = 0', 'named: case body')
        call assert(trim(out(14)) == '    end select sel', 'named: end select')
        call assert(trim(out(15)) == '    integer :: a, b', 'named: double colon unaffected')
        call assert(trim(out(16)) == '    y(1:2) = 0', 'named: section colon unaffected')
        call assert(trim(out(17)) == 'end subroutine s', 'named: back to level 0')
    end subroutine test_named_constructs

    subroutine test_comment_only_line()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(4)
        inp(1) = 'subroutine foo()'
        inp(2) = '! a comment'
        inp(3) = 'x = 1'
        inp(4) = 'end subroutine foo'
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(2)) == '    ! a comment', 'comment: indented with block')
    end subroutine test_comment_only_line

    subroutine test_preprocessor_passthrough()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(4)
        inp(1) = 'subroutine foo()'
        inp(2) = '#ifdef DEBUG'
        inp(3) = 'x = 1'
        inp(4) = 'end subroutine foo'
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(2)) == '#ifdef DEBUG', 'preprocessor: passed through unchanged')
        call assert(trim(out(3)) == '    x = 1', 'preprocessor: normal line still indented')
    end subroutine test_preprocessor_passthrough

    subroutine test_empty_line_preserved()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(5)
        inp(1) = 'subroutine foo()'
        inp(2) = ''
        inp(3) = 'x = 1'
        inp(4) = ''
        inp(5) = 'end subroutine foo'
        call fmt(inp, 5, out, n_out)
        call assert(trim(out(2)) == '', 'empty: preserved as empty')
        call assert(trim(out(3)) == '    x = 1', 'after empty: still indented')
        call assert(trim(out(4)) == '', 'empty: second blank preserved')
    end subroutine test_empty_line_preserved

    subroutine test_nested_blocks()
        character(len=MAX_LINE_LEN) :: out(12)
        integer :: n_out
        character(len=64) :: inp(9)
        inp(1) = 'subroutine foo()'
        inp(2) = 'do i = 1, n'
        inp(3) = 'if (x > 0) then'
        inp(4) = 'y = 1'
        inp(5) = 'end if'
        inp(6) = 'end do'
        inp(7) = 'end subroutine foo'
        inp(8) = ''
        inp(9) = ''
        call fmt(inp, 9, out, n_out)
        call assert(trim(out(1)) == 'subroutine foo()', 'nested: sub at 0')
        call assert(trim(out(2)) == '    do i = 1, n', 'nested: do at 1')
        call assert(trim(out(3)) == '        if (x > 0) then', 'nested: if at 2')
        call assert(trim(out(4)) == '            y = 1', 'nested: body at 3')
        call assert(trim(out(5)) == '        end if', 'nested: end if at 2')
        call assert(trim(out(6)) == '    end do', 'nested: end do at 1')
        call assert(trim(out(7)) == 'end subroutine foo', 'nested: end sub at 0')
    end subroutine test_nested_blocks

    subroutine test_where_block()
        character(len=MAX_LINE_LEN) :: out(6)
        integer :: n_out
        character(len=64) :: inp(4)
        ! block where
        inp(1) = 'where (a > 0)'
        inp(2) = 'b = 1'
        inp(3) = 'end where'
        inp(4) = ''
        call fmt(inp, 4, out, n_out)
        call assert(trim(out(1)) == 'where (a > 0)', 'where: header at 0')
        call assert(trim(out(2)) == '    b = 1', 'where: body indented')
        call assert(trim(out(3)) == 'end where', 'where: end at 0')
    end subroutine test_where_block

end program test_fmt
