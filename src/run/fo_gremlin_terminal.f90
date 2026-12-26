module fo_gremlin_terminal
    !! The last status of an ended session, which stays when the next owner takes
    !! the lane, and the place of the journal of each session.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_gremlin_paths, only: gremlin_state_base, gremlin_project_identity, &
        gremlin_key, safe_name, private_folders, read_record, state_code, STATE_OK, &
        STATE_NONE, STATE_CONFLICT, STATE_INVALID
    use fo_state_files, only: publish_text
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: folder_create, folder_list, folder_remove_tree, &
        folder_sync, name_rename, random_name
    implicit none
    private
    public :: terminal_journal_path, terminal_publish, terminal_read, terminal_latest

    type :: place_t
        character(len=:), allocatable :: lane       ! folder of the ended sessions
        character(len=:), allocatable :: record     ! folder of this session
        character(len=:), allocatable :: journals   ! folder of its journal
        character(len=:), allocatable :: identity   ! what the record is about
    end type place_t

contains

    subroutine terminal_journal_path(project, lane, session, path, code)
        !! The journal of the session, whose folder is created.
        character(len=*), intent(in) :: project, lane, session
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: code
        type(place_t) :: place

        path = ''
        call find_place(project, lane, session, place, code)
        if (code == STATE_OK) call private_folders(place%journals, code)
        if (code == STATE_OK) path = place%journals//'/journal.jsonl'
    end subroutine terminal_journal_path

    subroutine terminal_publish(project, lane, session, text, code)
        !! Keeps `text` as the last status of the session. The first one stays.
        character(len=*), intent(in) :: project, lane, session, text
        integer, intent(out) :: code
        type(place_t) :: place
        type(status_t) :: status, other
        character(len=:), allocatable :: stage, suffix

        code = STATE_INVALID
        if (len(text) == 0 .or. index(text, achar(0)) > 0) return
        call find_place(project, lane, session, place, code)
        if (code == STATE_OK) call private_folders(place%lane, code)
        if (code == STATE_OK) call private_folders(place%journals, code)
        if (code == STATE_OK) call check_identity(place, code)
        if (code /= STATE_NONE) return
        call random_name(suffix, status)
        stage = place%lane//'/.'//session//'.'//suffix//'.tmp'
        if (status%ok()) call folder_create(stage, status, permissions=int(o'700'))
        code = state_code(status)
        if (code /= STATE_OK) return
        call publish_text(stage//'/identity', place%identity, status)
        if (status%ok()) call publish_text(stage//'/status', text, status)
        if (status%ok()) call publish_text(stage//'/journal-path', &
            place%journals//'/journal.jsonl', status)
        if (status%ok()) call folder_sync(stage, status)
        if (status%ok()) call name_rename(stage, place%record, status, replace=.false.)
        code = state_code(status)
        if (code /= STATE_OK) call folder_remove_tree(stage, other)
        if (code == STATE_CONFLICT) call check_identity(place, code)
        if (code /= STATE_OK) return
        call folder_sync(place%lane, status)
        code = state_code(status)
    end subroutine terminal_publish

    subroutine terminal_read(project, lane, session, text, journal, code)
        character(len=*), intent(in) :: project, lane, session
        character(len=:), allocatable, intent(out) :: text, journal
        integer, intent(out) :: code
        type(place_t) :: place

        text = ''
        journal = ''
        call find_place(project, lane, session, place, code)
        if (code == STATE_OK) call check_identity(place, code)
        if (code == STATE_OK) call read_record(place%record//'/status', text, code)
        if (code == STATE_OK) call read_record(place%record//'/journal-path', journal, code)
        if (code == STATE_OK .and. journal /= place%journals//'/journal.jsonl') &
            code = STATE_CONFLICT
    end subroutine terminal_read

    subroutine terminal_latest(project, lane, session, code)
        !! The ended session whose owner started last.
        character(len=*), intent(in) :: project, lane
        character(len=:), allocatable, intent(out) :: session
        integer, intent(out) :: code
        type(place_t) :: place
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer(int64) :: time(2), best(2)
        integer :: i

        session = ''
        call find_place(project, lane, 'x', place, code)
        if (code /= STATE_OK) return
        call folder_list(place%lane, names, kinds, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        best = -1
        do i = 1, names%n
            if (.not. safe_name(names%items(i)%s)) cycle
            call session_start(names%items(i)%s, time)
            if (time(1) < best(1) .or. (time(1) == best(1) .and. time(2) <= best(2))) cycle
            best = time
            session = names%items(i)%s
        end do
        if (len(session) == 0) code = STATE_NONE
    end subroutine terminal_latest

    subroutine session_start(session, time)
        !! Seconds and nanoseconds in the name NUMBER-SECONDS-NANOSECONDS, -1 for
        !! any other name.
        character(len=*), intent(in) :: session
        integer(int64), intent(out) :: time(2)
        integer :: first, second, ios

        time = -1
        first = index(session, '-')
        second = index(session, '-', back=.true.)
        if (first == 0 .or. second < first + 2 .or. second == len(session)) return
        if (verify(session(first + 1:), '-0123456789') > 0 .or. &
            index(session(first + 1:second - 1), '-') > 0) return
        read (session(first + 1:second - 1), *, iostat=ios) time(1)
        if (ios == 0) read (session(second + 1:), *, iostat=ios) time(2)
        if (ios /= 0) time = -1
    end subroutine session_start

    subroutine find_place(project, lane, session, place, code)
        character(len=*), intent(in) :: project, lane, session
        type(place_t), intent(out) :: place
        integer, intent(out) :: code
        character(len=:), allocatable :: base, canonical, key

        code = STATE_INVALID
        if (len_trim(project) == 0 .or. len_trim(lane) == 0 .or. &
            .not. safe_name(session)) return
        call gremlin_project_identity(project, canonical, .true., code)
        if (code == STATE_OK) call gremlin_state_base(base, code)
        if (code /= STATE_OK) return
        ! The NUL belongs to the names since the first version.
        key = gremlin_key(canonical//achar(0))//'/'//gremlin_key(trim(lane))
        place%lane = base//'/fo/gremlin/terminal/'//key
        place%record = place%lane//'/'//session
        place%journals = base//'/fo/gremlin/session-journals/'//key//'/'//session
        place%identity = canonical//achar(10)//trim(lane)//achar(10)//session//achar(10)
    end subroutine find_place

    subroutine check_identity(place, code)
        !! STATE_NONE without a record, STATE_CONFLICT if it is about another
        !! session, which can only happen if two names have the same key.
        type(place_t), intent(in) :: place
        integer, intent(out) :: code
        character(len=:), allocatable :: identity

        call read_record(place%record//'/identity', identity, code)
        if (code == STATE_OK .and. identity /= place%identity) code = STATE_CONFLICT
    end subroutine check_identity

end module fo_gremlin_terminal
