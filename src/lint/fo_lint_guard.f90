module fo_lint_guard
    !! `fo lint --guard BASE`: a change that weakens what humans review fails
    !! on its own, also when agents merge. Flagged are removed or changed
    !! `!$fo require`/`ensure` contracts, added or changed `!$fo assume`,
    !! added `!$fo unsafe` markers and larger tolerances in tests. A commit
    !! trailer `Safety-sign-off: NAME` in BASE..HEAD records the human
    !! approval and turns the failure into a report.
    use fo_process, only: process_run_argv_logged, argv_push
    use fo_util, only: make_tmpfile, delete_tmpfile, read_text_file_alloc
    implicit none
    private

    public :: contract_guard

contains

    subroutine contract_guard(dir, base, text, exitcode)
        character(len=*), intent(in) :: dir, base
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: exitcode
        character(len=:), allocatable :: diff, log, report
        integer :: count, status

        text = ''
        exitcode = 0
        call git_output(dir, [character(len=64) :: 'diff', '--unified=0', '--no-color', &
            trim(base), '--'], diff, status)
        if (status /= 0) then
            text = 'fo lint --guard: git diff against '//trim(base)//' failed'// &
                new_line('a')
            exitcode = 2
            return
        end if
        call git_output(dir, [character(len=64) :: 'log', '--format=%B', &
            trim(base)//'..HEAD'], log, status)
        if (status /= 0) log = ''
        call scan_diff(diff, report, count)
        if (count == 0) then
            text = 'guard: no weakened contract, new assumption, unsafe marker or '// &
                'looser tolerance'//new_line('a')
            return
        end if
        text = report
        if (index(log, 'Safety-sign-off:') > 0) then
            text = text//'guard: signed off in the commit messages'//new_line('a')
        else
            text = text//'guard: needs a commit trailer Safety-sign-off: NAME'// &
                new_line('a')
            exitcode = 1
        end if
    end subroutine contract_guard

    subroutine git_output(dir, words, output, status)
        character(len=*), intent(in) :: dir, words(:)
        character(len=:), allocatable, intent(out) :: output
        integer, intent(out) :: status
        character(len=512) :: logfile
        character(len=:), allocatable :: packed
        integer :: n_args, k, exitcode

        packed = ''
        n_args = 0
        call argv_push(packed, n_args, 'git')
        do k = 1, size(words)
            call argv_push(packed, n_args, trim(words(k)))
        end do
        call make_tmpfile('fo-guard', logfile)
        call process_run_argv_logged(dir, packed, n_args, trim(logfile), .false., 60, &
            exitcode, heartbeat_s=0)
        call read_text_file_alloc(trim(logfile), output, status)
        call delete_tmpfile(logfile)
        if (status == 0 .and. exitcode /= 0) status = exitcode
    end subroutine git_output

    subroutine scan_diff(diff, report, count)
        character(len=*), intent(in) :: diff
        character(len=:), allocatable, intent(out) :: report
        integer, intent(out) :: count
        character(len=:), allocatable :: line, file, body
        character(len=:), allocatable :: old_lines(:), new_lines(:)
        integer :: start, k, old_line, new_line_no, plus_at
        integer, allocatable :: old_no(:), new_no(:)

        report = ''
        count = 0
        file = ''
        allocate (character(len=512) :: old_lines(0), new_lines(0))
        allocate (old_no(0), new_no(0))
        start = 1
        old_line = 0
        new_line_no = 0
        do while (start <= len(diff))
            k = index(diff(start:), new_line('a'))
            if (k == 0) then
                line = diff(start:)
                start = len(diff) + 1
            else
                line = diff(start:start + k - 2)
                start = start + k
            end if
            if (index(line, '+++ ') == 1) then
                call flush_hunk()
                file = line(5:)
                if (index(file, 'b/') == 1) file = file(3:)
                cycle
            end if
            if (index(line, '--- ') == 1 .or. index(line, 'diff ') == 1 .or. &
                index(line, 'index ') == 1) cycle
            if (index(line, '@@') == 1) then
                call flush_hunk()
                old_line = hunk_start(line, '-')
                plus_at = index(line, '+')
                new_line_no = hunk_start(line(plus_at:), '+')
                cycle
            end if
            if (len(line) == 0) cycle
            body = line(2:)
            if (line(1:1) == '-') then
                old_lines = [character(len=512) :: old_lines, body]
                old_no = [old_no, old_line]
                old_line = old_line + 1
            else if (line(1:1) == '+') then
                new_lines = [character(len=512) :: new_lines, body]
                new_no = [new_no, new_line_no]
                new_line_no = new_line_no + 1
            end if
        end do
        call flush_hunk()
    contains
        subroutine flush_hunk()
            integer :: i, j
            logical :: kept
            character(len=:), allocatable :: t

            do i = 1, size(old_lines)
                t = lower(adjustl(old_lines(i)))
                if (index(t, '!$fo require(') /= 1 .and. index(t, '!$fo ensure(') /= 1) &
                    cycle
                kept = .false.
                do j = 1, size(new_lines)
                    if (trim(adjustl(new_lines(j))) == trim(adjustl(old_lines(i)))) &
                        kept = .true.
                end do
                if (.not. kept) call flag(old_no(i), 'contract removed or changed: '// &
                    trim(adjustl(old_lines(i))))
            end do
            do j = 1, size(new_lines)
                t = lower(adjustl(new_lines(j)))
                if (index(t, '!$fo assume(') /= 1 .and. index(t, '!$fo unsafe(') /= 1) &
                    cycle
                kept = .false.
                do i = 1, size(old_lines)
                    if (trim(adjustl(new_lines(j))) == trim(adjustl(old_lines(i)))) &
                        kept = .true.
                end do
                if (kept) cycle
                if (index(t, '!$fo assume(') == 1) then
                    call flag(new_no(j), 'assumption added or changed: '// &
                        trim(adjustl(new_lines(j))))
                else
                    call flag(new_no(j), 'unsafe marker added: '// &
                        trim(adjustl(new_lines(j))))
                end if
            end do
            if (index(file, 'test') > 0) then
                do i = 1, min(size(old_lines), size(new_lines))
                    if (looser(old_lines(i), new_lines(i))) call flag(new_no(i), &
                        'tolerance loosened: '//trim(adjustl(new_lines(i))))
                end do
            end if
            deallocate (old_lines, new_lines, old_no, new_no)
            allocate (character(len=512) :: old_lines(0), new_lines(0))
            allocate (old_no(0), new_no(0))
        end subroutine flush_hunk

        subroutine flag(number, message)
            integer, intent(in) :: number
            character(len=*), intent(in) :: message
            character(len=16) :: buffer

            write (buffer, '(i0)') number
            report = report//'guard: '//file//':'//trim(buffer)//': '//message// &
                new_line('a')
            count = count + 1
        end subroutine flag
    end subroutine scan_diff

    integer function hunk_start(text, sign) result(first)
        !! First line number of `-a,b` or `+c,d` in a hunk header.
        character(len=*), intent(in) :: text
        character(len=1), intent(in) :: sign
        integer :: at, finish, ios

        first = 0
        at = index(text, sign)
        if (at == 0) return
        finish = at + scan(text(at + 1:), ', ')
        if (finish == at) finish = len(text) + 1
        read (text(at + 1:finish - 1), *, iostat=ios) first
        if (ios /= 0) first = 0
    end function hunk_start

    logical function looser(old_text, new_text)
        !! A tolerance line whose first number grew.
        character(len=*), intent(in) :: old_text, new_text
        real :: a, b
        logical :: ok_a, ok_b
        character(len=:), allocatable :: o, n

        looser = .false.
        o = lower(old_text)
        n = lower(new_text)
        if (.not. names_tolerance(o) .or. .not. names_tolerance(n)) return
        call first_number(o, a, ok_a)
        call first_number(n, b, ok_b)
        if (ok_a .and. ok_b) looser = b > a
    end function looser

    logical function names_tolerance(text)
        character(len=*), intent(in) :: text

        names_tolerance = index(text, 'tol') > 0 .or. index(text, 'eps') > 0
    end function names_tolerance

    subroutine first_number(text, value, ok)
        !! First real literal after '=' or ',' such as 1.0e-12_dp or 1d-8.
        character(len=*), intent(in) :: text
        real, intent(out) :: value
        logical, intent(out) :: ok
        integer :: k, j, ios
        character(len=:), allocatable :: token

        ok = .false.
        value = 0
        do k = 1, len(text)
            if (index('0123456789', text(k:k)) == 0) cycle
            if (k > 1) then
                if (index('abcdefghijklmnopqrstuvwxyz_', text(k - 1:k - 1)) > 0) cycle
            end if
            j = k
            do while (j <= len(text))
                if (index('0123456789.ed+-', text(j:j)) == 0) exit
                if ((text(j:j) == '+' .or. text(j:j) == '-') .and. j > k) then
                    if (index('ed', text(j - 1:j - 1)) == 0) exit
                end if
                j = j + 1
            end do
            token = text(k:j - 1)
            read (token, *, iostat=ios) value
            if (ios == 0 .and. (index(token, '.') > 0 .or. index(token, 'e') > 0 .or. &
                index(token, 'd') > 0)) then
                ok = .true.
                return
            end if
        end do
    end subroutine first_number

    pure function lower(text) result(out)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: out
        integer :: i, c

        out = text
        do i = 1, len(text)
            c = iachar(text(i:i))
            if (c >= iachar('A') .and. c <= iachar('Z')) out(i:i) = achar(c + 32)
        end do
    end function lower

end module fo_lint_guard
