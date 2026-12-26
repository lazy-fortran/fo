module fo_gremlin_state
    !! The owner of a lane: one process holds the lock of the lane's folder, tells
    !! its status there and obeys requests to stop.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_execution_scratch, only: scratch_state, scratch_release
    use fo_gremlin_paths, only: state_code, state_message, gremlin_project_paths, &
        safe_name, private_folders, read_record, remove_record, next_line, process_is, &
        own_identity, keep_lock, let_lock_go, STATE_OK, STATE_DENIED, STATE_NONE, &
        STATE_GONE, STATE_FULL, STATE_BUSY, STATE_INVALID
    use fo_state_files, only: publish_text
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_UNSUPPORTED
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, &
        file_info, file_is_own, folder_list, folder_remove_tree, folder_sync, &
        process_identity, system_process_id, system_parent_id, system_catch_stop, &
        system_stop_requested, time_now, time_sleep, OPEN_READ_WRITE, &
        CREATE_IF_MISSING, KIND_FOLDER
    implicit none
    private

    integer, parameter, public :: GREMLIN_STATE_TEXT_MAX = 65536
    integer, parameter :: PATH_LEN = 4096, DRIVER_DIGEST_LEN = 64
    integer(int64), parameter :: SECOND = 1000000000_int64

    type, public :: gremlin_session_t
        character(len=:), allocatable :: state_dir
        character(len=:), allocatable :: session_id
        character(len=:), allocatable :: project_key
        character(len=:), allocatable :: lane_id
        character(len=:), allocatable :: owner_start
        character(len=:), allocatable :: recovered_session_id
        character(len=PATH_LEN) :: driver_path = ''
        character(len=DRIVER_DIGEST_LEN) :: driver_digest = ''
        integer(int64) :: driver_size = 0_int64
        integer :: owner_pid = 0
        type(file_t) :: lock
        logical :: owner = .false.
        logical :: attached = .false.
    end type gremlin_session_t

    type :: owner_t
        !! The file "owner" of a lane.
        character(len=:), allocatable :: id, start
        integer :: pid = 0
    end type owner_t

    public :: gremlin_session_acquire, gremlin_session_publish
    public :: gremlin_session_read, gremlin_session_release
    public :: gremlin_session_state_dir, gremlin_session_retire_views
    public :: gremlin_session_recovery_complete
    public :: gremlin_session_request_stop, gremlin_session_stop_requested
    public :: gremlin_session_process_matches, gremlin_client_identity
    public :: gremlin_session_bind_task, gremlin_owner_trap_term
    public :: gremlin_session_bind_lease, gremlin_session_renew_lease

contains

    subroutine gremlin_session_state_dir(project_dir, lane_id, state_dir, ierr, message)
        character(len=*), intent(in) :: project_dir, lane_id
        character(len=*), intent(out) :: state_dir, message
        integer, intent(out) :: ierr
        character(len=:), allocatable :: dir, canonical

        call lane_folder(project_dir, lane_id, .true., dir, canonical, ierr)
        state_dir = dir
        message = state_message(ierr)
    end subroutine gremlin_session_state_dir

    subroutine lane_folder(project, lane, vanished, dir, canonical, code)
        character(len=*), intent(in) :: project, lane
        logical, intent(in) :: vanished
        character(len=:), allocatable, intent(out) :: dir, canonical
        integer, intent(out) :: code
        character(len=:), allocatable :: root
        character(len=33) :: key

        dir = ''
        call gremlin_project_paths(project, lane, vanished, root, canonical, key, code)
        if (code == STATE_OK) dir = root//'/projects/'//key
    end subroutine lane_folder

    subroutine gremlin_session_acquire(project_dir, lane_id, session, ierr, message)
        !! Makes this process the owner of the lane, or attaches to the owner
        !! that is there.
        character(len=*), intent(in) :: project_dir, lane_id
        type(gremlin_session_t), intent(out) :: session
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer :: attempt

        ! Files of the previous owner can vanish while they are cleaned up
        ! (STATE_NONE), and its lock is free a moment before it has ended
        ! (STATE_BUSY). Both release the lane lock and can be repeated.
        do attempt = 1, 5
            session = gremlin_session_t()
            call acquire_once(project_dir, lane_id, session, ierr)
            if (ierr /= STATE_NONE .and. ierr /= STATE_BUSY) exit
            call time_sleep(SECOND/20)
        end do
        message = state_message(ierr)
        if (ierr /= STATE_OK) return
        session%project_key = trim(project_dir)
        session%lane_id = trim(lane_id)
        session%attached = .not. session%owner
        if (session%owner) call keep_lock(session%lock)
    end subroutine gremlin_session_acquire

    subroutine acquire_once(project, lane, session, code)
        character(len=*), intent(in) :: project, lane
        type(gremlin_session_t), intent(inout) :: session
        integer, intent(out) :: code
        type(owner_t) :: owner
        type(status_t) :: status
        character(len=:), allocatable :: canonical

        ! Only an existing project starts a lane.
        call lane_folder(project, lane, .false., session%state_dir, canonical, code)
        if (code == STATE_OK) call private_folders(session%state_dir, code)
        if (code /= STATE_OK) return
        session%recovered_session_id = ''
        call file_open(session%lock, session%state_dir//'/owner.lock', OPEN_READ_WRITE, &
            status, CREATE_IF_MISSING, int(o'600'))
        code = state_code(status)
        if (code /= STATE_OK) return
        call lock_or_attach(session, code)
        if (code == STATE_OK .and. session%owner) then
            call read_owner(session%state_dir, owner, code)
            if (code == STATE_OK) then
                if (process_is(owner%pid, owner%start)) code = STATE_BUSY
            else if (code == STATE_NONE) then
                code = STATE_OK
            end if
            if (code == STATE_OK) call release_view_scratch(session%state_dir, code)
            if (code == STATE_OK) call find_recovery(session%state_dir, owner, &
                session%recovered_session_id, code)
            if (code == STATE_OK) call become_owner(session, canonical, lane, code)
        end if
        if (code /= STATE_OK) session%owner = .false.
        if (.not. session%owner) call file_close(session%lock, status)
    end subroutine acquire_once

    subroutine lock_or_attach(session, code)
        !! Takes the lock or finds its living holder. Between both, the holder
        !! may not have written its name yet, or may be ending.
        type(gremlin_session_t), intent(inout) :: session
        integer, intent(out) :: code
        type(owner_t) :: owner
        type(status_t) :: status
        integer :: attempt

        do attempt = 1, 100
            call file_lock(session%lock, status, wait=.false.)
            code = state_code(status)
            session%owner = code == STATE_OK
            if (status%code /= STD_ERR_BUSY) return
            call read_owner(session%state_dir, owner, code)
            if (code == STATE_OK) then
                if (process_is(owner%pid, owner%start)) then
                    session%session_id = owner%id
                    session%owner_start = owner%start
                    session%owner_pid = owner%pid
                    return
                end if
            end if
            call time_sleep(SECOND/100)
        end do
        code = STATE_FULL
    end subroutine lock_or_attach

    subroutine find_recovery(dir, previous, id, code)
        !! The ended session whose journal the new owner takes over. Its name
        !! stays in a file until the journal is taken over, whoever crashes
        !! meanwhile.
        character(len=*), intent(in) :: dir
        type(owner_t), intent(in) :: previous
        character(len=:), allocatable, intent(out) :: id
        integer, intent(out) :: code
        type(status_t) :: status

        call read_recovery_source(dir, id, code)
        if (code /= STATE_NONE) return
        code = STATE_OK
        if (previous%pid <= 0) return
        id = previous%id
        call publish_text(dir//'/recovery.source', id//achar(10), status)
        code = state_code(status)
    end subroutine find_recovery

    subroutine become_owner(session, canonical, lane, code)
        type(gremlin_session_t), intent(inout) :: session
        character(len=*), intent(in) :: canonical, lane
        integer, intent(out) :: code
        type(status_t) :: status
        integer(int64) :: now
        character(len=64) :: id
        character(len=12) :: pid

        call own_identity(session%owner_pid, session%owner_start, code)
        if (code == STATE_OK) call remove_record(session%state_dir//'/status', code)
        if (code == STATE_OK) call clear_requests(session%state_dir, code)
        if (code /= STATE_OK) return
        now = time_now()
        write (id, '(i0,a,i0,a,i9.9)') session%owner_pid, '-', now/SECOND, '-', &
            modulo(now, SECOND)
        write (pid, '(i0)') session%owner_pid
        session%session_id = trim(id)
        call publish_text(session%state_dir//'/owner', trim(id)//achar(10)//trim(pid)// &
            achar(10)//session%owner_start//achar(10)//canonical//achar(10)// &
            trim(lane)//achar(10), status)
        code = state_code(status)
    end subroutine become_owner

    subroutine clear_requests(dir, code)
        !! Drops the request to stop and the bonds of the previous owner.
        character(len=*), intent(in) :: dir
        integer, intent(out) :: code
        call remove_record(dir//'/stop.request', code)
        if (code == STATE_OK) call remove_record(dir//'/task.owner', code)
        if (code == STATE_OK) call remove_record(dir//'/lease.owner', code)
    end subroutine clear_requests

    subroutine read_owner(dir, owner, code)
        character(len=*), intent(in) :: dir
        type(owner_t), intent(out) :: owner
        integer, intent(out) :: code
        character(len=:), allocatable :: text, pid
        integer :: ios

        call read_record(dir//'/owner', text, code)
        if (code /= STATE_OK) return
        call next_line(text, owner%id)
        call next_line(text, pid)
        call next_line(text, owner%start)
        read (pid, *, iostat=ios) owner%pid
        if (ios /= 0 .or. len(owner%id) == 0 .or. len(owner%start) == 0) then
            owner%pid = 0
            code = STATE_INVALID
        end if
    end subroutine read_owner

    subroutine read_recovery_source(dir, id, code)
        character(len=*), intent(in) :: dir
        character(len=:), allocatable, intent(out) :: id
        integer, intent(out) :: code
        character(len=:), allocatable :: text
        logical :: complete

        id = ''
        call read_record(dir//'/recovery.source', text, code)
        if (code /= STATE_OK) return
        call next_line(text, id, complete)
        if (complete .and. len(text) == 0 .and. safe_name(id)) return
        id = ''
        code = STATE_INVALID
    end subroutine read_recovery_source

    subroutine check_ownership(session, code)
        !! The lock file may have been replaced, and the owner file too.
        type(gremlin_session_t), intent(in) :: session
        integer, intent(out) :: code
        type(owner_t) :: owner
        logical :: held

        call holds_lock(session, held, code)
        if (code /= STATE_OK) return
        call read_owner(session%state_dir, owner, code)
        if (code /= STATE_OK) return
        if (.not. held .or. owner%id /= session%session_id .or. &
            owner%pid /= system_process_id() .or. &
            .not. process_is(owner%pid, owner%start)) code = STATE_DENIED
    end subroutine check_ownership

    subroutine holds_lock(session, held, code)
        !! Whether the lock file at its place is still the one that is locked.
        type(gremlin_session_t), intent(in) :: session
        logical, intent(out) :: held
        integer, intent(out) :: code
        type(file_info_t) :: mine, there
        type(status_t) :: status

        held = .false.
        call file_info(session%lock, mine, status)
        if (status%ok()) call file_info(session%state_dir//'/owner.lock', there, status)
        code = state_code(status)
        held = code == STATE_OK .and. mine%device == there%device .and. &
            mine%id == there%id
    end subroutine holds_lock

    subroutine gremlin_session_recovery_complete(session, ierr, message)
        !! The journal of the previous session has been taken over.
        type(gremlin_session_t), intent(in) :: session
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(status_t) :: status
        character(len=:), allocatable :: pending

        ierr = STATE_OK
        message = ''
        if (.not. allocated(session%recovered_session_id)) return
        if (len_trim(session%recovered_session_id) == 0) return
        if (.not. session%owner) then
            ierr = STATE_DENIED
            message = 'only the live owner may complete journal recovery'
            return
        end if
        call check_ownership(session, ierr)
        if (ierr == STATE_OK) then
            call read_recovery_source(session%state_dir, pending, ierr)
            if (ierr == STATE_NONE) then
                ierr = STATE_OK
            else if (ierr == STATE_OK) then
                if (pending /= session%recovered_session_id) ierr = STATE_DENIED
                if (ierr == STATE_OK) &
                    call remove_record(session%state_dir//'/recovery.source', ierr)
                if (ierr == STATE_OK) then
                    call folder_sync(session%state_dir, status)
                    ierr = state_code(status)
                end if
            end if
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_recovery_complete

    subroutine gremlin_session_publish(session, status_text, ierr, message)
        type(gremlin_session_t), intent(in) :: session
        character(len=*), intent(in) :: status_text
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(status_t) :: status

        if (.not. session%owner .or. .not. allocated(session%state_dir) .or. &
            .not. allocated(session%session_id)) then
            ierr = STATE_DENIED
            message = 'only the live session owner may publish status'
            return
        end if
        if (len(status_text) > GREMLIN_STATE_TEXT_MAX) then
            ierr = STATE_INVALID
            message = 'status exceeds the bounded state record size'
            return
        end if
        call check_ownership(session, ierr)
        if (ierr == STATE_OK) then
            call publish_text(session%state_dir//'/status', status_text, status)
            ierr = state_code(status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_publish

    subroutine gremlin_session_read(project_dir, lane_id, session_id, owner_pid, &
            owner_start, status_text, ierr, message)
        !! The living owner of a lane and its status, blank before the first one.
        character(len=*), intent(in) :: project_dir, lane_id
        character(len=*), intent(out) :: session_id, owner_start, status_text
        integer, intent(out) :: owner_pid, ierr
        character(len=*), intent(out) :: message
        type(owner_t) :: owner
        character(len=:), allocatable :: dir, text

        session_id = ''
        owner_start = ''
        status_text = ''
        call living_owner(project_dir, lane_id, dir, owner, ierr)
        owner_pid = owner%pid
        if (ierr == STATE_OK) then
            session_id = owner%id
            owner_start = owner%start
            call read_record(dir//'/status', text, ierr)
            if (ierr == STATE_NONE) ierr = STATE_OK
            status_text = text
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_read

    subroutine living_owner(project, lane, dir, owner, code)
        character(len=*), intent(in) :: project, lane
        character(len=:), allocatable, intent(out) :: dir
        type(owner_t), intent(out) :: owner
        integer, intent(out) :: code
        character(len=:), allocatable :: canonical

        call lane_folder(project, lane, .true., dir, canonical, code)
        if (code == STATE_OK) call read_owner(dir, owner, code)
        if (code /= STATE_OK) return
        if (.not. process_is(owner%pid, owner%start)) code = STATE_GONE
    end subroutine living_owner

    subroutine gremlin_session_release(session, ierr, message)
        type(gremlin_session_t), intent(inout) :: session
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(status_t) :: status

        if (.not. session%owner) then
            ierr = STATE_DENIED
            message = 'only the live session owner may release ownership'
            return
        end if
        call check_ownership(session, ierr)
        if (ierr == STATE_OK) call clear_requests(session%state_dir, ierr)
        if (ierr == STATE_OK) call remove_record(session%state_dir//'/status', ierr)
        if (ierr == STATE_OK) call remove_record(session%state_dir//'/owner', ierr)
        message = state_message(ierr)
        if (ierr /= STATE_OK) return
        call folder_sync(session%state_dir, status)
        call let_lock_go(session%lock)
        call file_close(session%lock, status)
        session%owner = .false.
    end subroutine gremlin_session_release

    subroutine gremlin_session_retire_views(session, ierr)
        !! Removes the execution views that no scratch folder marks as active.
        type(gremlin_session_t), intent(in) :: session
        integer, intent(out) :: ierr
        type(string_list_t) :: views
        type(status_t) :: status
        character(len=:), allocatable :: scratch
        integer :: i

        call check_ownership(session, ierr)
        if (ierr == STATE_OK .and. .not. file_is_own(session%state_dir)) &
            ierr = STATE_DENIED
        if (ierr /= STATE_OK) return
        call list_views(session%state_dir, .false., views, ierr)
        do i = 1, views%n
            if (ierr /= STATE_OK) return
            associate (view => views%items(i)%s)
                call check_view(view, ierr)
                if (ierr == STATE_OK) call scratch_state(view, scratch, ierr)
                if (ierr /= STATE_OK) return
                if (len(scratch) > 0) cycle
                call scratch_release(view, ierr)
                if (ierr /= STATE_OK) return
                call folder_remove_tree(view, status)
                ierr = state_code(status)
            end associate
        end do
        if (ierr /= STATE_OK .or. views%n == 0) return
        call folder_sync(session%state_dir//'/views', status)
        ierr = state_code(status)
    end subroutine gremlin_session_retire_views

    subroutine release_view_scratch(dir, code)
        !! The programs of the previous owner have ended before its lock was
        !! free. Its views stay, their scratch folders go.
        character(len=*), intent(in) :: dir
        integer, intent(out) :: code
        type(string_list_t) :: views
        integer :: i

        call list_views(dir, .true., views, code)
        do i = 1, views%n
            if (code /= STATE_OK) return
            call check_view(views%items(i)%s, code)
            if (code == STATE_OK) call scratch_release(views%items(i)%s, code)
            if (code == STATE_NONE) code = STATE_OK     ! swept meanwhile
        end do
    end subroutine release_view_scratch

    subroutine list_views(dir, unfinished, views, code)
        !! The full names of the execution views of a lane, on request also those
        !! that were being built.
        character(len=*), intent(in) :: dir
        logical, intent(in) :: unfinished
        type(string_list_t), intent(out) :: views
        integer, intent(out) :: code
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i

        call check_view(dir//'/views', code)
        if (code == STATE_NONE) code = STATE_OK
        if (code /= STATE_OK) return
        call folder_list(dir//'/views', names, kinds, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
        do i = 1, names%n
            if (index(names%items(i)%s, 'execution-') == 1 .or. (unfinished .and. &
                index(names%items(i)%s, '.building-execution-') == 1)) &
                call views%push(dir//'/views/'//names%items(i)%s)
        end do
    end subroutine list_views

    subroutine check_view(path, code)
        character(len=*), intent(in) :: path
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(path, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (info%kind /= KIND_FOLDER .or. .not. file_is_own(path)) code = STATE_DENIED
    end subroutine check_view

    subroutine gremlin_session_request_stop(project_dir, lane_id, session_id, ierr, message)
        character(len=*), intent(in) :: project_dir, lane_id, session_id
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(owner_t) :: owner
        type(status_t) :: status
        character(len=:), allocatable :: dir

        call living_owner(project_dir, lane_id, dir, owner, ierr)
        if (ierr == STATE_OK) then
            if (owner%id /= trim(session_id)) ierr = STATE_DENIED
        end if
        if (ierr == STATE_OK) then
            call publish_text(dir//'/stop.request', trim(session_id), status)
            ierr = state_code(status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_request_stop

    subroutine gremlin_session_stop_requested(session, requested, ierr, message)
        type(gremlin_session_t), intent(in) :: session
        logical, intent(out) :: requested
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=:), allocatable :: text
        logical :: held

        ierr = STATE_OK
        message = ''
        requested = .false.
        if (.not. session%owner .or. .not. allocated(session%state_dir)) then
            ierr = STATE_DENIED
            message = 'only the live session owner may poll stop requests'
            return
        end if
        requested = system_stop_requested()
        if (requested) return
        ! A lane whose folder has vanished or was created again, for example by
        ! a program that creates its working folder, has nothing left to own.
        call holds_lock(session, held, ierr)
        requested = ierr == STATE_NONE .or. (ierr == STATE_OK .and. .not. held)
        if (ierr == STATE_NONE) ierr = STATE_OK
        if (.not. requested .and. ierr == STATE_OK) &
            requested = client_gone(session%state_dir) .or. lease_over(session%state_dir)
        if (.not. requested .and. ierr == STATE_OK) then
            call read_record(session%state_dir//'/stop.request', text, ierr)
            if (ierr == STATE_NONE) ierr = STATE_OK
            requested = ierr == STATE_OK .and. len(text) > 0 .and. &
                text == session%session_id
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_stop_requested

    logical function client_gone(dir)
        !! Whether the lane belongs to a client process that has ended.
        character(len=*), intent(in) :: dir
        character(len=:), allocatable :: text
        character(len=64) :: start
        integer :: code, pid, ios

        client_gone = .false.
        call read_record(dir//'/task.owner', text, code)
        if (code /= STATE_OK) return
        read (text, *, iostat=ios) pid, start
        if (ios == 0 .and. pid > 0) client_gone = .not. process_is(pid, start)
    end function client_gone

    logical function lease_over(dir)
        !! Whether no client has read a leased lane for the time of its lease.
        character(len=*), intent(in) :: dir
        integer(int64) :: seconds, renewed
        call read_lease(dir, seconds, renewed)
        lease_over = seconds > 0 .and. time_now() - renewed > seconds*SECOND
    end function lease_over

    subroutine read_lease(dir, seconds, renewed)
        !! 0 seconds for a lane without a lease.
        character(len=*), intent(in) :: dir
        integer(int64), intent(out) :: seconds, renewed
        character(len=:), allocatable :: text
        integer :: code, ios

        seconds = 0
        call read_record(dir//'/lease.owner', text, code, renewed)
        if (code /= STATE_OK) return
        read (text, *, iostat=ios) seconds
        if (ios /= 0) seconds = 0
    end subroutine read_lease

    subroutine write_lease(dir, seconds, code)
        character(len=*), intent(in) :: dir
        integer(int64), intent(in) :: seconds
        integer, intent(out) :: code
        type(status_t) :: status
        character(len=24) :: number

        write (number, '(i0)') seconds
        call publish_text(dir//'/lease.owner', trim(number)//achar(10), status)
        code = state_code(status)
    end subroutine write_lease

    subroutine gremlin_client_identity(parent, pid, start, ierr)
        !! Number and identity of this process, or of its parent, as the client
        !! that creates a lane for its own lifetime.
        logical, intent(in) :: parent
        integer, intent(out) :: pid, ierr
        character(len=*), intent(out) :: start
        type(status_t) :: status
        character(len=:), allocatable :: identity

        start = ''
        pid = merge(system_parent_id(), system_process_id(), parent)
        ierr = STATE_GONE
        if (pid <= 1) return
        call process_identity(pid, identity, status)
        ierr = state_code(status)
        start = identity
    end subroutine gremlin_client_identity

    subroutine gremlin_session_bind_task(session, pid, start, ierr, message)
        !! Make the owner's lane stop when the client process pid/start ends.
        type(gremlin_session_t), intent(in) :: session
        integer, intent(in) :: pid
        character(len=*), intent(in) :: start
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(status_t) :: status
        character(len=12) :: number

        ierr = STATE_INVALID
        if (pid > 0) then
            write (number, '(i0)') pid
            call publish_text(session%state_dir//'/task.owner', &
                trim(number)//' '//trim(start)//achar(10), status)
            ierr = state_code(status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_session_bind_task

    subroutine gremlin_session_bind_lease(session, seconds, ierr, message)
        !! Make the owner's lane stop after `seconds` without a client read.
        type(gremlin_session_t), intent(in) :: session
        integer, intent(in) :: seconds
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        ierr = STATE_INVALID
        if (seconds > 0) call write_lease(session%state_dir, int(seconds, int64), ierr)
        message = state_message(ierr)
    end subroutine gremlin_session_bind_lease

    subroutine gremlin_session_renew_lease(project_dir, lane_id)
        !! A client read renews a leased lane; a failed renewal only shortens it.
        character(len=*), intent(in) :: project_dir, lane_id
        character(len=:), allocatable :: dir, canonical
        integer(int64) :: seconds, renewed
        integer :: ierr

        call lane_folder(project_dir, lane_id, .true., dir, canonical, ierr)
        if (ierr /= STATE_OK) return
        call read_lease(dir, seconds, renewed)
        if (seconds > 0) call write_lease(dir, seconds, ierr)
    end subroutine gremlin_session_renew_lease

    subroutine gremlin_owner_trap_term(ierr)
        !! The first polite request to end this process stops its lane as
        !! `fo gremlin stop` does. Windows has no such request.
        integer, intent(out) :: ierr
        type(status_t) :: status

        call system_catch_stop(status)
        ierr = state_code(status)
        if (status%code == STD_ERR_UNSUPPORTED) ierr = STATE_OK
    end subroutine gremlin_owner_trap_term

    logical function gremlin_session_process_matches(session)
        type(gremlin_session_t), intent(in) :: session
        gremlin_session_process_matches = .false.
        if (.not. allocated(session%owner_start)) return
        gremlin_session_process_matches = process_is(session%owner_pid, session%owner_start)
    end function gremlin_session_process_matches

end module fo_gremlin_state
