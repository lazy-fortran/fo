program test_state_files
    !! Logs that hold each record once: a second process, a crash in the middle
    !! of a line and foreign content must not damage them.
    use fo_state_files
    use fo_test_harness, only: make_scratch, assert_true, remove_tree, finish_assertions
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_read_all, file_write_all, file_close
    implicit none

    character(len=*), parameter :: LF = achar(10)

    character(len=:), allocatable :: scratch, log, text
    type(status_t) :: status
    type(file_t) :: first, second

    call make_scratch('fo-state-files', scratch)
    log = trim(scratch)//'/log'

    call assert_true(add('a', 'a=1') == APPEND_OK, 'first record')
    call assert_true(add('b', 'b=2') == APPEND_OK, 'second record')
    call assert_true(add('a', 'a=1') == APPEND_OK, 'the same record again')
    call expect('a=1'//LF//'b=2'//LF, 'each record is there once')
    call assert_true(add('a', 'a=3') == APPEND_CONFLICT, 'another record of that name')
    call expect('a=1'//LF//'b=2'//LF, 'a conflict changes nothing')

    ! longer than the next record, so that writing over it leaves a rest
    call file_write_all(log, 'a=1'//LF//'c=unfinished line', status)
    call assert_true(add('b', 'b=2') == APPEND_OK, 'record after an unfinished line')
    call expect('a=1'//LF//'b=2'//LF, 'the unfinished line is gone')

    call file_write_all(log, 'a=1'//LF//'a=1'//LF, status)
    call assert_true(add('a', 'a=1') == APPEND_CONFLICT, 'a name that is there twice')
    call file_write_all(log, 'no record'//LF, status)
    call assert_true(add('a', 'a=1') == APPEND_INVALID, 'foreign content')
    call file_write_all(log, 'c='//repeat('x', 40)//LF, status)
    call assert_true(add('a', 'a=1') == APPEND_TOO_LONG, 'a line beyond the limit')
    call file_write_all(log, 'c='//repeat('x', 18)//LF, status)
    call assert_true(add('a', 'a=1') == APPEND_OK, 'a line at the limit')

    call open_locked(first, trim(scratch)//'/lock', status)
    call open_locked(second, trim(scratch)//'/lock', status, wait=.false.)
    call assert_true(.not. status%ok(), 'a lock excludes others')
    call file_close(first, status)
    call open_locked(second, trim(scratch)//'/lock', status, wait=.false.)
    call assert_true(status%ok(), 'until its file is closed')
    call file_close(second, status)
    call remove_tree(scratch)
    call finish_assertions()

contains

    integer function add(id, record)
        character(len=*), intent(in) :: id, record
        add = append_once(log, id, record, 20, APPEND_CONFLICT, class_of)
    end function add

    integer function class_of(line, id)
        character(len=*), intent(in) :: line, id
        integer :: at
        at = index(line, '=')
        class_of = LINE_OTHER
        if (at == 0) class_of = LINE_INVALID
        if (at > 0) then
            if (line(:at - 1) == id) class_of = LINE_SAME
        end if
    end function class_of

    subroutine expect(wanted, what)
        character(len=*), intent(in) :: wanted, what
        call file_read_all(log, text, status)
        call assert_true(len(text) == len(wanted) .and. text == wanted, what)
    end subroutine expect

end program test_state_files
