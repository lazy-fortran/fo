module fo_state_files
    !! Small files that several fo processes share: locks, records that are
    !! replaced in one step, and logs that hold each record once.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_fs, only: fs_parent_path
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, &
        file_info, file_read_at, file_write_at, file_resize, file_sync, &
        file_write_all, folder_sync, OPEN_READ_WRITE, CREATE_IF_MISSING
    implicit none
    private
    public :: open_locked, publish_text, sync_parent, append_once
    public :: LINE_OTHER, LINE_SAME, LINE_INVALID
    public :: APPEND_OK, APPEND_INVALID, APPEND_IO_ERROR, APPEND_CONFLICT, &
        APPEND_TOO_LONG

    integer, parameter :: LINE_OTHER = 0, LINE_SAME = 1, LINE_INVALID = -1
    integer, parameter :: APPEND_OK = 0, APPEND_INVALID = 1, APPEND_IO_ERROR = 2, &
        APPEND_CONFLICT = 3, APPEND_TOO_LONG = 4

    abstract interface
        integer function line_class(line, id)
            !! LINE_SAME if the line records `id`, LINE_INVALID for no record.
            character(len=*), intent(in) :: line, id
        end function line_class
    end interface

contains

    subroutine open_locked(file, path, status, shared, wait)
        !! Closing the file, also by the end of the process, ends the lock.
        type(file_t), intent(out) :: file
        character(len=*), intent(in) :: path
        type(status_t), intent(out) :: status
        logical, intent(in), optional :: shared, wait
        type(status_t) :: closing

        call file_open(file, path, OPEN_READ_WRITE, status, CREATE_IF_MISSING, &
            int(o'600'))
        if (.not. status%ok()) return
        call file_lock(file, status, shared, wait)
        if (.not. status%ok()) call file_close(file, closing)
    end subroutine open_locked

    subroutine publish_text(path, text, status)
        !! Readers and a power failure find the old or the new content.
        character(len=*), intent(in) :: path, text
        type(status_t), intent(out) :: status
        call file_write_all(path, text, status, permissions=int(o'600'), &
            permanent=.true.)
    end subroutine publish_text

    subroutine sync_parent(path, status)
        character(len=*), intent(in) :: path
        type(status_t), intent(out) :: status
        character(len=4096) :: parent
        call fs_parent_path(path, parent)
        call folder_sync(trim(parent), status)
    end subroutine sync_parent

    integer function append_once(path, id, record, line_max, duplicate, classify) &
            result(outcome)
        !! Appends the line `record` unless a line with this `id` is there. An
        !! incomplete last line, left by a crash, is cut off first. `duplicate`
        !! is the outcome for a log that holds the id twice.
        character(len=*), intent(in) :: path, id, record
        integer, intent(in) :: line_max, duplicate
        procedure(line_class) :: classify
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer(int64) :: got, first, last, complete
        logical :: found, identical

        outcome = APPEND_IO_ERROR
        call open_locked(file, path, status)
        if (.not. status%ok()) return
        append: block
            call file_info(file, info, status)
            if (.not. status%ok()) exit append
            allocate (character(len=info%size) :: text)
            call file_read_at(file, 0_int64, text, info%size, got, status)
            if (.not. status%ok() .or. got /= info%size) exit append
            found = .false.
            identical = .false.
            complete = 0
            first = 1
            do last = 1, info%size
                if (text(last:last) /= achar(10)) cycle
                if (last - first > line_max) then
                    outcome = APPEND_TOO_LONG
                    exit append
                end if
                select case (classify(text(first:last - 1), id))
                case (LINE_INVALID)
                    outcome = APPEND_INVALID
                    exit append
                case (LINE_SAME)
                    if (found) then
                        outcome = duplicate
                        exit append
                    end if
                    found = .true.
                    identical = last - first == len(record) .and. &
                        text(first:last - 1) == record
                end select
                complete = last
                first = last + 1
            end do
            if (complete < info%size) then
                call file_resize(file, complete, status)
                if (.not. status%ok()) exit append
            end if
            if (found .and. .not. identical) then
                outcome = APPEND_CONFLICT
                exit append
            end if
            if (.not. found) then
                call file_write_at(file, complete, record//achar(10), &
                    len(record, int64) + 1, status)
                if (.not. status%ok()) exit append
            end if
            call file_sync(file, status)
            if (status%ok()) call sync_parent(path, status)
            if (status%ok()) outcome = APPEND_OK
        end block append
        call file_close(file, status)
    end function append_once

end module fo_state_files
