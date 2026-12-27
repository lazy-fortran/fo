module fo_unused_imports
    !! Takes the names out of `use m, only: ...` that fortcheck found to be
    !! needed by nothing. A place that is not simple text stays as it is.
    use fo_language, only: language_check, message_t
    use fo_source_files, only: source_files
    use fortstd_status, only: status_t
    use fortstd_string, only: starts_with, string_list_t, to_lower
    use fortstd_system, only: file_read_all, file_write_all
    implicit none
    private
    public :: fix_unused_imports, is_import

    character(len=1), parameter :: NL = achar(10)
    character(len=*), parameter :: LETTERS = &
        'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'

contains

    elemental logical function is_import(advice)
        type(message_t), intent(in) :: advice

        is_import = advice%rule == 'unused-import'
    end function is_import

    pure function imported_name(message) result(name)
        type(message_t), intent(in) :: message
        character(len=:), allocatable :: name

        name = message%reason(index(message%reason, ': ', back=.true.) + 2:)
    end function imported_name

    subroutine fix_unused_imports(root, n_removed, n_remaining, reason)
        !! `reason`: why the check was not possible, or empty.
        character(len=*), intent(in) :: root
        integer, intent(out) :: n_removed, n_remaining
        character(len=:), allocatable, intent(out) :: reason
        type(string_list_t) :: checked
        type(message_t), allocatable :: mistakes(:), advice(:)
        logical :: is_complete
        integer :: i, first, status

        n_removed = 0
        n_remaining = 0
        call source_files(root, checked, status)
        call language_check(root, checked, mistakes, is_complete, reason, advice)
        advice = pack(advice, is_import(advice))
        if (size(mistakes) + size(advice) == 0 .and. .not. is_complete) &
            reason = 'the files cannot be read, see fo lint'
        first = 1
        do i = 1, size(advice)
            if (i < size(advice)) then
                if (advice(i + 1)%file == advice(i)%file) cycle
            end if
            call fix_file(advice(first:i), n_removed, n_remaining)
            first = i + 1
        end do
    end subroutine fix_unused_imports

    subroutine fix_file(advice, n_removed, n_remaining)
        !! `advice` in the order of the lines, of one file.
        type(message_t), intent(in) :: advice(:)
        integer, intent(inout) :: n_removed, n_remaining
        character(len=:), allocatable :: text, name
        type(status_t) :: status
        logical :: is_removed
        integer :: at, i, k, removed

        call file_read_all(advice(1)%file, text, status)
        removed = 0
        ! From behind, so that the places in front stay right.
        do i = size(advice), 1, -1
            if (.not. status%ok() .or. advice(i)%column == 0) exit
            at = 1
            do k = 2, advice(i)%line
                at = at + index(text(at:), NL)
            end do
            at = at + advice(i)%column - 1
            name = imported_name(advice(i))
            is_removed = .false.
            if (at + len(name) - 1 <= len(text)) then
                if (to_lower(text(at:at + len(name) - 1)) == to_lower(name)) &
                    call remove_name(text, at, at + len(name), is_removed)
            end if
            if (is_removed) removed = removed + 1
        end do
        if (removed > 0) call file_write_all(advice(1)%file, text, status)
        if (.not. status%ok()) removed = 0
        n_removed = n_removed + removed
        n_remaining = n_remaining + size(advice) - removed
    end subroutine fix_file

    subroutine remove_name(text, first, name_end, is_removed)
        character(len=:), allocatable, intent(inout) :: text
        integer, intent(in) :: first, name_end      !! behind the name
        logical, intent(out) :: is_removed
        integer :: behind, next, before, start, finish

        is_removed = .false.
        behind = name_end
        next = next_sign(text, behind)
        if (starts_with(text(next:), '=>')) then
            next = next_sign(text, next + 2)
            behind = next + verify(text(next:)//' ', LETTERS) - 1
            if (to_lower(text(next:behind - 1)) == 'operator') &
                behind = next + index(text(next:), ')')
            next = next_sign(text, behind)
        end if
        if (text(next:min(next, len(text))) == ',') then
            finish = next + verify(text(next + 1:)//NL, ' ')
            if (index(text(first:finish - 1), '!') > 0) return
            text = text(:first - 1)//text(finish:)
            call drop_empty_line(text, first)
            is_removed = .true.
            return
        end if
        if (.not. is_end(text, next)) return
        before = last_sign(text, first)
        if (before == 0) return
        if (text(before:before) == ',') then
            text = text(:before - 1)//comments(text(before + 1:first - 1))//text(behind:)
            is_removed = .true.
        else if (index(text(before:first), '!') == 0) then      ! the only name
            start = start_of_use(text, before)
            if (start == 0) return
            finish = index(text(behind:)//NL, NL) + behind
            if (verify(text(behind:finish - 2), ' ') > 0) return
            text = text(:start - 1)//text(finish:)
            is_removed = .true.
        end if
    end subroutine remove_name

    pure integer function next_sign(text, from) result(at)
        !! Behind blanks and the ends of continued lines.
        character(len=*), intent(in) :: text
        integer, intent(in) :: from
        integer :: line

        at = from + verify(text(from:)//NL, ' ') - 1
        do while (at <= len(text))
            if (text(at:at) /= '&') return
            line = at + 1
            do
                line = line + index(text(line:)//NL, NL)
                at = line + verify(text(line:)//NL, ' ') - 1
                if (at > len(text)) return
                if (text(at:at) /= '!' .and. text(at:at) /= NL) exit
            end do
            if (text(at:at) == '&') at = at + verify(text(at + 1:)//NL, ' ')
        end do
    end function next_sign

    pure integer function last_sign(text, from) result(at)
        !! In front of a name, behind comments. 0: neither a comma nor `only:`.
        character(len=*), intent(in) :: text
        integer, intent(in) :: from
        integer :: comment, line

        at = from
        do
            at = verify(text(:at - 1), ' &', back=.true.)
            if (at == 0) return
            if (text(at:at) /= NL) exit
            line = index(text(:at - 1), NL, back=.true.) + 1
            comment = index(text(line:at), '!')
            if (comment > 0) at = line + comment - 1
        end do
        if (index(',:', text(at:at)) == 0) at = 0
    end function last_sign

    pure function comments(text) result(kept)
        !! Of the lines between the last name that stays and one that does not.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: kept
        integer :: line, behind, start

        kept = ''
        line = 1
        do while (line <= len(text))
            behind = line + index(text(line:)//NL, NL)
            start = index(text(line:behind - 2), '!')
            if (start > 0) then
                if (line > 1) kept = kept//NL//repeat(' ', start - 2)
                kept = kept//' '//text(line + start - 1:behind - 2)
            end if
            line = behind
        end do
    end function comments

    pure logical function is_end(text, at)
        !! Of a statement.
        character(len=*), intent(in) :: text
        integer, intent(in) :: at

        is_end = at > len(text)
        if (.not. is_end) is_end = text(at:at) == NL .or. text(at:at) == '!'
    end function is_end

    pure integer function start_of_use(text, before) result(start)
        !! Of the line on which the statement begins. 0: something else is there.
        character(len=*), intent(in) :: text
        integer, intent(in) :: before

        start = before
        do
            start = index(text(:start - 1), NL, back=.true.) + 1
            if (starts_with(adjustl(to_lower(text(start:before))), 'use')) exit
            if (start == 1) exit
        end do
        if (.not. starts_with(adjustl(to_lower(text(start:before))), 'use')) start = 0
        if (index(text(max(start, 1):before), ';') > 0) start = 0
    end function start_of_use

    pure subroutine drop_empty_line(text, at)
        !! Of a continued statement, if only `&` is left on it.
        character(len=:), allocatable, intent(inout) :: text
        integer, intent(in) :: at
        integer :: start, finish

        start = index(text(:at - 1), NL, back=.true.) + 1
        finish = start + index(text(start:)//NL, NL) - 1
        if (verify(text(start:finish - 1), ' &') > 0) return
        text = text(:start - 1)//text(finish + 1:)
    end subroutine drop_empty_line

end module fo_unused_imports
