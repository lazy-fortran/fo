module fo_gremlin_journal
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_state_files, only: append_once, publish_text, LINE_OTHER, LINE_SAME, &
        LINE_INVALID, APPEND_OK, APPEND_INVALID, APPEND_IO_ERROR, APPEND_CONFLICT, &
        APPEND_TOO_LONG
    use fortstd_json_parse, only: json_parser_t, json_event_t, json_parser_init_strict, &
        json_parser_next, JSON_OBJECT_START, JSON_OBJECT_END, JSON_ARRAY_START, &
        JSON_ARRAY_END, JSON_KEY, JSON_STRING, JSON_ERROR, JSON_END_OF_INPUT
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_info, &
        file_read_at, file_read_all, OPEN_READ
    implicit none
    private
    public :: journal_append, journal_read_page, journal_read_all, journal_compact_tail
    public :: journal_record_t
    public :: JOURNAL_OK, JOURNAL_INVALID, JOURNAL_IO_ERROR
    public :: JOURNAL_CONFLICT, JOURNAL_TOO_LARGE
    public :: JOURNAL_MAX_RECORD_BYTES

    integer, parameter :: JOURNAL_OK = APPEND_OK
    integer, parameter :: JOURNAL_INVALID = APPEND_INVALID
    integer, parameter :: JOURNAL_IO_ERROR = APPEND_IO_ERROR
    integer, parameter :: JOURNAL_CONFLICT = APPEND_CONFLICT
    integer, parameter :: JOURNAL_TOO_LARGE = APPEND_TOO_LONG
    integer, parameter :: COMPLETION_ID_MAX = 4095
    integer, parameter :: JOURNAL_MAX_RECORD_BYTES = 256 * 1024

    type :: journal_record_t
        character(len=:), allocatable :: json
    end type journal_record_t

contains

    subroutine journal_append(path, completion_id, jsonl_record, status, message)
        character(len=*), intent(in) :: path, completion_id, jsonl_record
        integer, intent(out) :: status
        character(len=*), intent(out) :: message
        character(len=:), allocatable :: id, record

        status = JOURNAL_INVALID
        message = 'invalid journal path, completion_id, or receipt'
        if (len_trim(path) == 0 .or. len_trim(completion_id) == 0 .or. &
            len_trim(jsonl_record) == 0) return
        id = trim(completion_id)
        record = trim(jsonl_record)
        if (index(path, achar(0)) > 0 .or. .not. within(id, 32, 126) .or. &
            len(id) > COMPLETION_ID_MAX) return
        if (len(record) > JOURNAL_MAX_RECORD_BYTES) then
            status = JOURNAL_TOO_LARGE
        else if (receipt_class(record, id) == LINE_SAME) then
            status = append_once(trim(path), id, record, JOURNAL_MAX_RECORD_BYTES, &
                JOURNAL_CONFLICT, receipt_class)
        end if
        select case (status)
        case (JOURNAL_OK)
            message = ''
        case (JOURNAL_INVALID)
            message = 'receipt must be valid JSON with a matching completion_id and pass/fail outcome'
        case (JOURNAL_CONFLICT)
            message = 'conflicting completion_id already exists in journal'
        case (JOURNAL_TOO_LARGE)
            message = 'receipt exceeds the maximum journal record size'
        case default
            status = JOURNAL_IO_ERROR
            message = 'journal append or durability sync failed'
        end select
    end subroutine journal_append

    integer function receipt_class(line, id)
        !! Whether `line` is the receipt of the case `id`, of another case, or
        !! no receipt.
        character(len=*), intent(in) :: line, id
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        character(len=:), allocatable :: key, found, outcome
        integer :: depth

        receipt_class = LINE_INVALID
        if (scan(line, achar(10)//achar(13)) > 0) return
        call json_parser_init_strict(parser, line)
        depth = 0
        key = ''
        do
            call json_parser_next(parser, event)
            select case (event%event_type)
            case (JSON_ERROR)
                return
            case (JSON_END_OF_INPUT)
                exit
            case (JSON_KEY)
                key = ''
                if (depth == 1) call move_alloc(event%string_val, key)
                cycle
            case (JSON_OBJECT_END, JSON_ARRAY_END)
                depth = depth - 1
                cycle
            case (JSON_OBJECT_START, JSON_ARRAY_START)
                if (depth == 0 .and. event%event_type == JSON_ARRAY_START) return
                depth = depth + 1
            end select
            if (same(key, 'completion_id')) then
                if (allocated(found) .or. event%event_type /= JSON_STRING) return
                call move_alloc(event%string_val, found)
            else if (same(key, 'outcome')) then
                if (allocated(outcome) .or. event%event_type /= JSON_STRING) return
                call move_alloc(event%string_val, outcome)
            end if
            key = ''
        end do
        if (.not. allocated(found) .or. .not. allocated(outcome)) return
        if (len(found) == 0 .or. .not. within(found, 1, 127)) return
        if (.not. (same(outcome, 'pass') .or. same(outcome, 'fail') .or. &
            same(outcome, 'skip'))) return
        receipt_class = merge(LINE_SAME, LINE_OTHER, same(found, id))
    end function receipt_class

    pure logical function same(a, b)
        !! Unlike `==`, blanks at the end count.
        character(len=*), intent(in) :: a, b
        same = len(a) == len(b) .and. a == b
    end function same

    pure logical function within(text, first, last)
        !! Whether all character codes of `text` lie between `first` and `last`.
        character(len=*), intent(in) :: text
        integer, intent(in) :: first, last
        integer :: i
        within = .true.
        do i = 1, len(text)
            within = within .and. iachar(text(i:i)) >= first .and. iachar(text(i:i)) <= last
        end do
    end function within

    subroutine journal_compact_tail(path, max_records, status, message)
        !! Keeps the last `max_records` receipts of a journal of more than twice
        !! as many. A crash leaves the old or the new journal.
        character(len=*), intent(in) :: path
        integer, intent(in) :: max_records
        integer, intent(out) :: status
        character(len=*), intent(out) :: message
        type(status_t) :: st
        character(len=:), allocatable :: text
        integer, allocatable :: start(:)
        integer :: records, last

        status = JOURNAL_INVALID
        message = 'invalid journal path or retention limit'
        if (len_trim(path) == 0 .or. max_records < 1) return
        status = JOURNAL_IO_ERROR
        message = 'cannot compact bounded campaign journal'
        call file_read_all(trim(path), text, st)
        if (st%code == STD_ERR_NOT_FOUND) then
            status = JOURNAL_OK
        else if (st%ok()) then
            ! Where the last receipts start, in a ring.
            allocate (start(0:max_records))
            start(0) = 1
            records = 0
            do last = 1, len(text)
                if (text(last:last) /= achar(10)) cycle
                if (receipt_class(text(start(modulo(records, max_records + 1)):last - 1), &
                    '') == LINE_INVALID) return
                records = records + 1
                start(modulo(records, max_records + 1)) = last + 1
            end do
            if (start(modulo(records, max_records + 1)) /= len(text) + 1) return
            if (records > 2*max_records) call publish_text(trim(path), &
                text(start(modulo(records + 1, max_records + 1)):), st)
            if (st%ok()) status = JOURNAL_OK
        end if
        if (status == JOURNAL_OK) message = ''
    end subroutine journal_compact_tail

    subroutine journal_read_page(path, byte_cursor, max_records, max_bytes, &
            records, next_cursor, status, message)
        !! The complete receipts from `byte_cursor` on. An incomplete last line
        !! is left for a later call.
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: byte_cursor, max_bytes
        integer, intent(in) :: max_records
        type(journal_record_t), allocatable, intent(out) :: records(:)
        integer(int64), intent(out) :: next_cursor
        integer, intent(out) :: status
        character(len=*), intent(out) :: message

        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: st, closing
        type(journal_record_t), allocatable :: buffer(:)
        character(len=:), allocatable :: text
        character(len=1) :: before
        integer(int64) :: n, got
        integer :: count, first, length, i

        status = JOURNAL_OK
        message = ''
        next_cursor = byte_cursor
        allocate (records(0))
        if (byte_cursor < 0 .or. max_records < 1 .or. max_bytes < 1 .or. &
            len_trim(path) == 0 .or. index(path, achar(0)) > 0) then
            status = JOURNAL_INVALID
            message = 'invalid journal page request'
            return
        end if
        call file_open(file, trim(path), OPEN_READ, st)
        if (st%code == STD_ERR_NOT_FOUND) then
            if (byte_cursor == 0_int64) return
            status = JOURNAL_INVALID
            message = 'journal cursor is beyond the empty journal'
            return
        end if
        before = achar(10)
        text = ''
        if (st%ok()) then
            call file_info(file, info, st)
            if (st%ok() .and. byte_cursor > 0) &
                call file_read_at(file, byte_cursor - 1, before, 1_int64, got, st)
            n = max(0_int64, min(info%size - byte_cursor, max_bytes))
            if (st%ok()) then
                deallocate (text)
                allocate (character(len=n) :: text)
                call file_read_at(file, byte_cursor, text, n, got, st)
                if (st%ok()) text = text(1:got)
            end if
            call file_close(file, closing)
        end if
        if (.not. st%ok()) then
            status = JOURNAL_IO_ERROR
            message = 'cannot read journal'
            return
        end if
        if (byte_cursor > info%size) then
            status = JOURNAL_INVALID
            message = 'journal cursor is beyond end of file'
            return
        end if
        if (before /= achar(10)) then
            status = JOURNAL_INVALID
            message = 'journal cursor is not at a complete record boundary'
            return
        end if

        allocate (buffer(max_records))
        count = 0
        first = 1
        do while (count < max_records)
            length = index(text(first:), achar(10)) - 1
            if (length > JOURNAL_MAX_RECORD_BYTES .or. (length < 0 .and. &
                len(text) - first + 1 > JOURNAL_MAX_RECORD_BYTES)) then
                status = JOURNAL_TOO_LARGE
                message = 'journal record exceeds the maximum record size'
                exit
            end if
            if (length < 0) then
                if (count == 0 .and. byte_cursor + len(text) < info%size) then
                    status = JOURNAL_TOO_LARGE
                    message = 'journal record exceeds the requested page byte limit'
                end if
                exit
            end if
            if (receipt_class(text(first:first + length - 1), '') == LINE_INVALID) then
                status = JOURNAL_INVALID
                message = 'journal contains an invalid or non-pass/fail receipt'
                exit
            end if
            count = count + 1
            buffer(count)%json = text(first:first + length - 1)
            first = first + length + 1
        end do
        next_cursor = byte_cursor + first - 1
        if (count == 0) return
        deallocate (records)
        allocate (records(count))
        do i = 1, count
            call move_alloc(buffer(i)%json, records(i)%json)
        end do
    end subroutine journal_read_page

    subroutine journal_read_all(path, records, status, message)
        !! Every record of a journal in order; an absent journal has none.
        character(len=*), intent(in) :: path
        type(journal_record_t), allocatable, intent(out) :: records(:)
        integer, intent(out) :: status
        character(len=*), intent(out) :: message
        type(journal_record_t), allocatable :: page(:), grown(:)
        integer(int64) :: cursor, next_cursor
        integer :: i, n

        allocate (records(0))
        cursor = 0_int64
        do
            call journal_read_page(path, cursor, 4096, &
                int(JOURNAL_MAX_RECORD_BYTES, int64)*64_int64, page, next_cursor, &
                status, message)
            if (status /= JOURNAL_OK .or. size(page) == 0) return
            if (next_cursor <= cursor) then
                status = JOURNAL_INVALID
                message = 'Gremlin journal cursor did not advance'
                return
            end if
            n = size(records)
            allocate (grown(n + size(page)))
            do i = 1, n
                call move_alloc(records(i)%json, grown(i)%json)
            end do
            do i = 1, size(page)
                call move_alloc(page(i)%json, grown(n + i)%json)
            end do
            call move_alloc(grown, records)
            cursor = next_cursor
        end do
    end subroutine journal_read_all

end module fo_gremlin_journal
