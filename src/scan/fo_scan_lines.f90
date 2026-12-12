module fo_scan_lines
    !! Program units and USE statements of a free-form source, read line by
    !! line as fpm reads them. Preprocessor directives are skipped, so the
    !! statements of every branch count, as in FortFront. A statement outside
    !! a program unit, an INCLUDE line, a USE or unit header after a ';' or a
    !! string continued over a line leaves the source undecided, and the
    !! caller parses it with FortFront.
    implicit none
    private

    public :: line_unit_t, line_use_t, line_scan_t, scan_source_lines

    integer, parameter :: MAX_WORD = 128

    type :: line_unit_t
        character(len=16) :: kind = ''
        character(len=MAX_WORD) :: name = ''
        !! For a submodule: ancestor[:parent] as written.
        character(len=2*MAX_WORD + 1) :: parent = ''
        integer :: line = 0
        integer :: column = 0
    end type line_unit_t

    type :: line_use_t
        character(len=MAX_WORD) :: name = ''
        logical :: intrinsic = .false.
        integer :: line = 0
        integer :: column = 0
    end type line_use_t

    type :: line_scan_t
        logical :: decided = .false.
        integer :: n_units = 0
        type(line_unit_t), allocatable :: units(:)
        integer :: n_uses = 0
        type(line_use_t), allocatable :: uses(:)
    end type line_scan_t

contains

    subroutine scan_source_lines(filename, scan)
        character(len=*), intent(in) :: filename
        type(line_scan_t), intent(out) :: scan
        character(len=:), allocatable :: text, statement
        character(len=16), allocatable :: stack(:)
        integer :: depth, pos, line_no, start_line, start_column
        logical :: ok, ended

        allocate (scan%units(4), scan%uses(16), stack(16))
        depth = 0
        call read_whole(filename, text, ok)
        if (.not. ok) return
        pos = 1
        line_no = 0
        do
            call next_statement(text, pos, line_no, statement, start_line, &
                start_column, ok, ended)
            if (.not. ok) return
            if (ended) exit
            if (len(statement) == 0) cycle
            call lower_in_place(statement)
            call classify_parts(statement, start_line, start_column, scan, stack, &
                depth, ok)
            if (.not. ok) return
        end do
        scan%decided = depth == 0 .and. scan%n_units > 0
    end subroutine scan_source_lines

    subroutine read_whole(filename, text, ok)
        character(len=*), intent(in) :: filename
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: ok
        integer :: unit, ios, size_bytes

        ok = .false.
        open (newunit=unit, file=filename, access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        inquire (unit=unit, size=size_bytes)
        if (size_bytes < 0) then
            close (unit)
            return
        end if
        allocate (character(len=size_bytes) :: text)
        if (size_bytes > 0) read (unit, iostat=ios) text
        close (unit)
        ok = ios == 0
    end subroutine read_whole

    subroutine next_statement(text, pos, line_no, statement, start_line, &
            start_column, ok, ended)
        !! The next logical line with comments and continuations removed, and
        !! the line and column where it starts.
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos, line_no
        character(len=:), allocatable, intent(out) :: statement
        integer, intent(out) :: start_line, start_column
        logical, intent(out) :: ok, ended
        integer :: line_end, first, last, i, amp
        character(len=1) :: quote
        logical :: continued, first_line

        ok = .true.
        ended = .false.
        statement = ''
        start_line = 0
        start_column = 0
        first_line = .true.
        do
            if (pos > len(text)) then
                ended = first_line
                if (.not. first_line) ok = .false.
                return
            end if
            line_end = index(text(pos:), achar(10))
            if (line_end == 0) then
                line_end = len(text) + 1
            else
                line_end = pos + line_end - 1
            end if
            line_no = line_no + 1
            first = pos
            last = line_end - 1
            pos = line_end + 1
            if (last >= first) then
                if (text(last:last) == achar(13)) last = last - 1
            end if
            do while (first <= last)
                if (text(first:first) /= ' ' .and. text(first:first) /= achar(9)) exit
                first = first + 1
            end do
            if (first > last .or. text(first:min(first, last)) == '!') then
                if (first_line) cycle
                ! A comment or blank line inside a continuation.
                cycle
            end if
            if (text(first:first) == '#') then
                ! A preprocessor directive, also one inside a continued
                ! statement: FortFront reads the statements of every branch,
                ! and so does this reader.
                cycle
            end if
            if (.not. first_line .and. text(first:first) == '&') first = first + 1
            ! Strip the comment, refusing a string continued over the line.
            quote = ' '
            do i = first, last
                if (quote /= ' ') then
                    if (text(i:i) == quote) quote = ' '
                    cycle
                end if
                select case (text(i:i))
                case ("'", '"')
                    quote = text(i:i)
                case ('!')
                    last = i - 1
                    exit
                end select
            end do
            if (quote /= ' ') then
                ok = .false.
                return
            end if
            do while (last >= first)
                if (text(last:last) /= ' ' .and. text(last:last) /= achar(9)) exit
                last = last - 1
            end do
            continued = .false.
            amp = last
            if (last >= first) then
                if (text(last:last) == '&') then
                    continued = .true.
                    amp = last - 1
                end if
            end if
            if (first_line) then
                start_line = line_no
                start_column = column_of(text, first)
            end if
            statement = statement//text(first:amp)
            first_line = .false.
            if (.not. continued) return
        end do
    end subroutine next_statement

    subroutine classify_parts(statement, line, column, scan, stack, depth, ok)
        !! The statements of a line separated by ';'. Only the first has a
        !! known position, so a USE or a unit header after a ';' is left to
        !! FortFront.
        character(len=*), intent(in) :: statement
        integer, intent(in) :: line, column
        type(line_scan_t), intent(inout) :: scan
        character(len=16), allocatable, intent(inout) :: stack(:)
        integer, intent(inout) :: depth
        logical, intent(out) :: ok
        integer :: first, k, n_uses, n_units
        character(len=1) :: quote

        ok = .true.
        first = 1
        quote = ' '
        do k = 1, len(statement) + 1
            if (k <= len(statement)) then
                if (quote /= ' ') then
                    if (statement(k:k) == quote) quote = ' '
                    cycle
                end if
                if (statement(k:k) == "'" .or. statement(k:k) == '"') then
                    quote = statement(k:k)
                    cycle
                end if
                if (statement(k:k) /= ';') cycle
            end if
            if (len_trim(statement(first:k - 1)) > 0) then
                n_uses = scan%n_uses
                n_units = scan%n_units
                call classify(adjustl(statement(first:k - 1)), line, column, scan, &
                    stack, depth, ok)
                if (.not. ok) return
                if (first > 1 .and. (scan%n_uses /= n_uses .or. &
                    scan%n_units /= n_units)) then
                    ok = .false.
                    return
                end if
            end if
            first = k + 1
        end do
    end subroutine classify_parts

    integer function column_of(text, at) result(column)
        character(len=*), intent(in) :: text
        integer, intent(in) :: at
        integer :: k

        k = index(text(:at), achar(10), back=.true.)
        column = at - k
    end function column_of

    subroutine classify(s, line, column, scan, stack, depth, ok)
        character(len=*), intent(in) :: s
        integer, intent(in) :: line, column
        type(line_scan_t), intent(inout) :: scan
        character(len=16), allocatable, intent(inout) :: stack(:)
        integer, intent(inout) :: depth
        logical, intent(out) :: ok
        character(len=MAX_WORD) :: w1, name
        character(len=16) :: kind
        character(len=:), allocatable :: rest
        integer :: p

        ok = .true.
        call word_at(s, 1, w1, p)
        if (len_trim(w1) == 0) then
            ! A statement label or a statement that starts with no name.
            ok = depth > 0
            return
        end if
        select case (trim(w1))
        case ('use')
            if (is_use(s, p)) then
                call record_use(s, p, line, column, scan, ok)
                return
            end if
        case ('include')
            ok = .false.
            return
        case ('end', 'endmodule', 'endsubmodule', 'endprogram', 'endfunction', &
                'endsubroutine', 'endinterface', 'endprocedure', 'endblock', &
                'endblockdata')
            call end_kind(s, kind)
            if (kind == '-') return
            if (depth == 0) then
                ok = .false.
                return
            end if
            if (kind == '' .or. kind == stack(depth)) then
                if (kind == '' .and. stack(depth) == 'interface') then
                    ok = .false.
                    return
                end if
                depth = depth - 1
            else
                ok = .false.
            end if
            return
        end select
        call header_kind(s, w1, p, kind, name, rest)
        if (kind == '') then
            ! Only a unit's statements may stand outside a header.
            ok = depth > 0
            return
        end if
        if (kind == 'procedure') then
            ! A generic list in an interface, or the body of a separate module
            ! procedure.
            if (depth > 0) then
                if (stack(depth) == 'interface') return
            end if
        end if
        if (kind == 'blockdata') then
            ok = .false.
            return
        end if
        if (depth == 0) then
            if (kind == 'interface' .or. kind == 'procedure') then
                ok = .false.
                return
            end if
            call add_unit(scan, kind, name, rest, line, column)
        end if
        call push(stack, depth, kind)
    end subroutine classify

    logical function is_use(s, p)
        !! USE followed by ',', '::' or a module name that ends the statement or
        !! precedes ',': not an assignment to a variable called use.
        character(len=*), intent(in) :: s
        integer, intent(in) :: p
        character(len=MAX_WORD) :: word
        integer :: q, next

        is_use = .false.
        q = skip_blanks(s, p)
        if (q > len(s)) return
        if (s(q:q) == ',' .or. s(q:q) == ':') then
            is_use = .true.
            return
        end if
        if (q == p) return
        call word_at(s, q, word, next)
        if (len_trim(word) == 0) return
        q = skip_blanks(s, next)
        is_use = q > len(s)
        if (.not. is_use) is_use = s(q:q) == ','
    end function is_use

    subroutine record_use(s, p, line, column, scan, ok)
        character(len=*), intent(in) :: s
        integer, intent(in) :: p, line, column
        type(line_scan_t), intent(inout) :: scan
        logical, intent(out) :: ok
        character(len=MAX_WORD) :: word
        integer :: q, next
        logical :: intrinsic
        type(line_use_t), allocatable :: grown(:)

        ok = .false.
        intrinsic = .false.
        q = skip_blanks(s, p)
        if (s(q:q) == ',') then
            call word_at(s, q + 1, word, next)
            q = next
            select case (trim(word))
            case ('intrinsic')
                intrinsic = .true.
            case ('non_intrinsic')
            case default
                return
            end select
            q = skip_blanks(s, q)
        end if
        if (q + 1 <= len(s)) then
            if (s(q:q + 1) == '::') q = q + 2
        end if
        call word_at(s, q, word, next)
        if (len_trim(word) == 0) return
        q = skip_blanks(s, next)
        if (q <= len(s)) then
            if (s(q:q) /= ',') return
        end if
        if (scan%n_uses == size(scan%uses)) then
            allocate (grown(2*size(scan%uses)))
            grown(:scan%n_uses) = scan%uses(:scan%n_uses)
            call move_alloc(grown, scan%uses)
        end if
        scan%n_uses = scan%n_uses + 1
        scan%uses(scan%n_uses) = line_use_t(word, intrinsic, line, column)
        ok = .true.
    end subroutine record_use

    subroutine end_kind(s, kind)
        !! '' for a bare END, the unit kind it names, or '-' for the end of a
        !! construct or a derived type.
        character(len=*), intent(in) :: s
        character(len=16), intent(out) :: kind
        character(len=MAX_WORD) :: w1, w2
        integer :: p, q

        call word_at(s, 1, w1, p)
        call word_at(s, p, w2, q)
        if (trim(w1) /= 'end') then
            ! ENDMODULE, ENDBLOCK DATA: the kind is glued to END.
            if (trim(w1) == 'endblock' .and. trim(w2) == 'data') then
                w2 = 'blockdata'
            else
                w2 = w1(4:)
            end if
        else if (trim(w2) == 'block') then
            call word_at(s, q, w1, p)
            if (trim(w1) == 'data') w2 = 'blockdata'
        end if
        select case (trim(w2))
        case ('')
            kind = ''
        case ('module', 'submodule', 'program', 'function', 'subroutine', &
                'interface', 'procedure', 'blockdata')
            kind = w2
        case default
            kind = '-'
        end select
    end subroutine end_kind

    subroutine header_kind(s, w1, p1, kind, name, rest)
        !! The kind and name of the unit or interface a statement opens, or ''.
        character(len=*), intent(in) :: s
        character(len=*), intent(in) :: w1
        integer, intent(in) :: p1
        character(len=16), intent(out) :: kind
        character(len=MAX_WORD), intent(out) :: name
        character(len=:), allocatable, intent(out) :: rest
        character(len=MAX_WORD) :: word
        integer :: p, q, close_paren

        kind = ''
        name = ''
        rest = ''
        word = w1
        p = p1
        select case (trim(word))
        case ('module')
            call word_at(s, p, name, q)
            if (trim(name) == 'procedure') then
                kind = 'procedure'
                return
            end if
            if (trim(name) == 'function' .or. trim(name) == 'subroutine') then
                call procedure_header(s, p, kind, name)
                return
            end if
            if (len_trim(name) == 0 .or. skip_blanks(s, q) <= len(s)) then
                name = ''
                return
            end if
            kind = 'module'
            return
        case ('submodule')
            q = skip_blanks(s, p)
            if (q > len(s)) return
            if (s(q:q) /= '(') return
            close_paren = index(s(q:), ')')
            if (close_paren == 0) return
            call remove_blanks(s(q + 1:q + close_paren - 2), rest)
            call word_at(s, q + close_paren, name, q)
            if (len_trim(name) == 0 .or. skip_blanks(s, q) <= len(s)) then
                name = ''
                return
            end if
            kind = 'submodule'
            return
        case ('program')
            call word_at(s, p, name, q)
            if (len_trim(name) == 0 .or. skip_blanks(s, q) <= len(s)) then
                name = ''
                return
            end if
            kind = 'program'
            return
        case ('interface')
            kind = 'interface'
            return
        case ('abstract')
            call word_at(s, p, word, q)
            if (trim(word) == 'interface' .and. skip_blanks(s, q) > len(s)) &
                kind = 'interface'
            return
        case ('block', 'blockdata')
            call word_at(s, p, word, q)
            if (trim(w1) == 'blockdata' .or. trim(word) == 'data') kind = 'blockdata'
            return
        end select
        call procedure_header(s, 1, kind, name)
    end subroutine header_kind

    subroutine procedure_header(s, start, kind, name)
        !! FUNCTION or SUBROUTINE after prefixes and a result type.
        character(len=*), intent(in) :: s
        integer, intent(in) :: start
        character(len=16), intent(out) :: kind
        character(len=MAX_WORD), intent(out) :: name
        character(len=MAX_WORD) :: word
        integer :: p, q, words

        kind = ''
        name = ''
        if (index(s, '::') > 0) return
        p = start
        do words = 1, 8
            call word_at(s, p, word, q)
            select case (trim(word))
            case ('function', 'subroutine')
                call word_at(s, q, name, p)
                if (len_trim(name) == 0) return
                p = skip_blanks(s, p)
                if (p <= len(s)) then
                    if (s(p:p) /= '(' .and. trim(word) == 'function') then
                        name = ''
                        return
                    end if
                    if (s(p:p) /= '(' .and. s(p:p) /= '&') then
                        name = ''
                        return
                    end if
                end if
                kind = word
                return
            case ('pure', 'impure', 'elemental', 'recursive', 'non_recursive', &
                    'module', 'simple', 'integer', 'real', 'complex', 'logical', &
                    'character', 'doubleprecision', 'double', 'precision', 'type', &
                    'class')
                p = skip_blanks(s, q)
                if (p <= len(s)) then
                    if (s(p:p) == '(') then
                        p = matching_paren(s, p)
                        if (p == 0) return
                        p = p + 1
                    else if (s(p:p) == '*') then
                        p = p + 1
                        call word_at(s, p, word, q)
                        p = q
                    end if
                end if
            case default
                return
            end select
        end do
    end subroutine procedure_header

    subroutine add_unit(scan, kind, name, parent, line, column)
        type(line_scan_t), intent(inout) :: scan
        character(len=*), intent(in) :: kind, name, parent
        integer, intent(in) :: line, column
        type(line_unit_t), allocatable :: grown(:)

        if (scan%n_units == size(scan%units)) then
            allocate (grown(2*size(scan%units)))
            grown(:scan%n_units) = scan%units(:scan%n_units)
            call move_alloc(grown, scan%units)
        end if
        scan%n_units = scan%n_units + 1
        scan%units(scan%n_units) = line_unit_t(kind, name, parent, line, column)
    end subroutine add_unit

    subroutine push(stack, depth, kind)
        character(len=16), allocatable, intent(inout) :: stack(:)
        integer, intent(inout) :: depth
        character(len=*), intent(in) :: kind
        character(len=16), allocatable :: grown(:)

        if (depth == size(stack)) then
            allocate (grown(2*size(stack)))
            grown(:depth) = stack(:depth)
            call move_alloc(grown, stack)
        end if
        depth = depth + 1
        stack(depth) = kind
    end subroutine push

    subroutine word_at(s, start, word, after)
        !! The name starting at the first non-blank at or after start.
        character(len=*), intent(in) :: s
        integer, intent(in) :: start
        character(len=MAX_WORD), intent(out) :: word
        integer, intent(out) :: after
        integer :: p, q

        word = ''
        p = skip_blanks(s, start)
        after = p
        if (p > len(s)) return
        if (.not. is_name_start(s(p:p))) return
        q = p
        do while (q < len(s))
            if (.not. is_name_char(s(q + 1:q + 1))) exit
            q = q + 1
        end do
        if (q - p + 1 > MAX_WORD) return
        word = s(p:q)
        after = q + 1
    end subroutine word_at

    integer function skip_blanks(s, start) result(p)
        character(len=*), intent(in) :: s
        integer, intent(in) :: start

        p = start
        do while (p <= len(s))
            if (s(p:p) /= ' ' .and. s(p:p) /= achar(9)) exit
            p = p + 1
        end do
    end function skip_blanks

    integer function matching_paren(s, open_at) result(close_at)
        character(len=*), intent(in) :: s
        integer, intent(in) :: open_at
        integer :: level, k

        close_at = 0
        level = 0
        do k = open_at, len(s)
            if (s(k:k) == '(') level = level + 1
            if (s(k:k) == ')') then
                level = level - 1
                if (level == 0) then
                    close_at = k
                    return
                end if
            end if
        end do
    end function matching_paren

    subroutine remove_blanks(s, packed)
        character(len=*), intent(in) :: s
        character(len=:), allocatable, intent(out) :: packed
        integer :: k

        packed = ''
        do k = 1, len(s)
            if (s(k:k) /= ' ' .and. s(k:k) /= achar(9)) packed = packed//s(k:k)
        end do
    end subroutine remove_blanks

    subroutine lower_in_place(s)
        character(len=*), intent(inout) :: s
        integer :: k

        do k = 1, len(s)
            if (s(k:k) >= 'A' .and. s(k:k) <= 'Z') s(k:k) = achar(iachar(s(k:k)) + 32)
        end do
    end subroutine lower_in_place

    logical function is_name_start(c)
        character(len=1), intent(in) :: c

        is_name_start = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function is_name_start

    logical function is_name_char(c)
        character(len=1), intent(in) :: c

        is_name_char = is_name_start(c) .or. (c >= '0' .and. c <= '9') .or. c == '_'
    end function is_name_char
end module fo_scan_lines
