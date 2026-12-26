module fo_gremlin_paths
    !! What all records of Gremlin share: where they are, how their owners are
    !! recognized and what the codes of failed operations mean.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_fs, only: fs_is_windows
    use fo_util, only: environment_text
    use fortstd_program, only: program_hold, program_let_go
    use fortstd_status, only: status_t, STD_OK, STD_ERR_NOT_FOUND, STD_ERR_ARGUMENT, &
        STD_ERR_EXISTS, STD_ERR_DENIED, STD_ERR_BUSY
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_info, &
        file_read_at, file_remove, file_unlock, folder_create, name_resolve, process_identity, &
        system_process_id, system_user_id, OPEN_READ, KIND_FOLDER
    implicit none
    private
    public :: state_code, state_message
    public :: gremlin_state_base, gremlin_project_identity, gremlin_project_paths
    public :: gremlin_key, safe_name, private_folders
    public :: read_record, remove_record, next_line
    public :: process_is, own_identity, keep_lock, let_lock_go

    ! Numbers that callers and messages have used since the first version.
    integer, parameter, public :: STATE_OK = 0, STATE_DENIED = 1, STATE_NONE = 2, &
        STATE_GONE = 3, STATE_FAILED = 5, STATE_FULL = 11, STATE_BUSY = 16, &
        STATE_CONFLICT = 17, STATE_INVALID = 22

    ! Not the number of the FNV-1a standard, which has one more digit. The
    ! folders of running lanes are named with it.
    integer(int64), parameter :: KEY_START = 1469598103934665603_int64
    integer(int64), parameter :: KEY_PRIME = 1099511628211_int64

contains

    pure integer function state_code(status)
        type(status_t), intent(in) :: status
        select case (status%code)
        case (STD_OK)
            state_code = STATE_OK
        case (STD_ERR_NOT_FOUND)
            state_code = STATE_NONE
        case (STD_ERR_DENIED)
            state_code = STATE_DENIED
        case (STD_ERR_BUSY)
            state_code = STATE_FULL
        case (STD_ERR_EXISTS)
            state_code = STATE_CONFLICT
        case (STD_ERR_ARGUMENT)
            state_code = STATE_INVALID
        case default
            state_code = STATE_FAILED
            if (status%system_error > STATE_INVALID) state_code = status%system_error
        end select
    end function state_code

    pure function state_message(code) result(message)
        integer, intent(in) :: code
        character(len=128) :: message
        select case (code)
        case (STATE_OK)
            message = ''
        case (STATE_FULL)
            message = 'resource capacity is full or configured inconsistently'
        case (STATE_BUSY)
            message = 'resource is busy because a lease or pin is still active'
        case (STATE_DENIED)
            message = 'operation requires current session or lease ownership'
        case (STATE_NONE)
            message = 'no Gremlin session state exists for this lane (the owner '// &
                'may have exited before publishing; check the lane logs directory)'
        case default
            write (message, '(a,i0)') 'Gremlin state provider error: ', code
        end select
    end function state_message

    subroutine gremlin_state_base(base, code)
        !! FO_GREMLIN_STATE_DIR, else a folder of this user in main memory
        !! (snapshots and views are rebuilt after a reboot and must not wear the
        !! disk, FO_GREMLIN_RAM=0 opts out), else the cache folder.
        character(len=:), allocatable, intent(out) :: base
        integer, intent(out) :: code
        character(len=*), parameter :: MEMORY = '/dev/shm'
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: value
        character(len=20) :: user

        code = STATE_OK
        call environment_text('FO_GREMLIN_STATE_DIR', base)
        if (len(base) > 0) return
        call environment_text('FO_GREMLIN_RAM', value)
        if (value /= '0' .and. .not. fs_is_windows()) then
            call file_info(MEMORY, info, status)
            if (status%ok() .and. info%kind == KIND_FOLDER .and. &
                (iand(info%permissions, int(o'2')) /= 0 .or. &
                info%owner == system_user_id())) then
                write (user, '(i0)') system_user_id()
                base = MEMORY//'/fo-gremlin-'//trim(user)
                return
            end if
        end if
        call environment_text('XDG_CACHE_HOME', base)
        if (len(base) == 0 .and. fs_is_windows()) &
            call environment_text('LOCALAPPDATA', base)
        if (len(base) > 0) return
        call environment_text('HOME', value)
        if (len(value) == 0) then
            code = STATE_NONE
        else
            base = value//'/.cache'
        end if
    end subroutine gremlin_state_base

    subroutine gremlin_project_identity(project, resolved, vanished, code)
        !! The project path that names the folders of its lanes. With `vanished`
        !! a deleted project keeps its lanes reachable: the missing end is
        !! appended to the deepest folder above that is there, as it was while
        !! the project existed, unless a part of it was a link.
        character(len=*), intent(in) :: project
        character(len=:), allocatable, intent(out) :: resolved
        logical, intent(in) :: vanished
        integer, intent(out) :: code
        type(status_t) :: status
        integer :: head

        head = len_trim(project)
        do
            call name_resolve(project(:head), resolved, status)
            code = state_code(status)
            if (code == STATE_OK) then
                resolved = resolved//project(head + 1:len_trim(project))
                return
            end if
            if (code /= STATE_NONE .or. .not. vanished) return
            head = index(project(:head), '/', back=.true.) - 1
            if (head < 1) return
        end do
    end subroutine gremlin_project_identity

    subroutine gremlin_project_paths(project, lane, vanished, root, canonical, key, code)
        !! The folder of all Gremlin state, the resolved project, and the
        !! project and lane as part of the names below that folder.
        character(len=*), intent(in) :: project, lane
        logical, intent(in) :: vanished
        character(len=:), allocatable, intent(out) :: root, canonical
        character(len=33), intent(out) :: key
        integer, intent(out) :: code

        key = ''
        call gremlin_state_base(root, code)
        if (code /= STATE_OK) return
        root = root//'/fo/gremlin'
        call gremlin_project_identity(project, canonical, vanished, code)
        if (code == STATE_OK) key = gremlin_key(canonical)//'/'//gremlin_key(trim(lane))
    end subroutine gremlin_project_paths

    pure function gremlin_key(text) result(key)
        !! 16 hexadecimal digits that stand for `text` in the name of a folder.
        character(len=*), intent(in) :: text
        character(len=16) :: key
        character(len=*), parameter :: DIGITS = '0123456789abcdef'
        integer(int64) :: hash
        integer :: i, digit

        hash = KEY_START
        do i = 1, len(text)
            hash = ieor(hash, int(iachar(text(i:i)), int64))*KEY_PRIME
        end do
        do i = 1, 16
            digit = int(ibits(hash, 64 - 4*i, 4))
            key(i:i) = DIGITS(digit + 1:digit + 1)
        end do
    end function gremlin_key

    pure logical function safe_name(name)
        !! Whether `name` can be the name of a file without any other meaning.
        character(len=*), intent(in) :: name
        safe_name = len(name) >= 1 .and. len(name) <= 120 .and. verify(name, '-_'// &
            '0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ') == 0
    end function safe_name

    subroutine private_folders(path, code)
        !! Creates the folder and those above it that are missing, for this user.
        character(len=*), intent(in) :: path
        integer, intent(out) :: code
        type(status_t) :: status
        call folder_create(path, status, permissions=int(o'700'), parents=.true.)
        code = state_code(status)
    end subroutine private_folders

    subroutine read_record(path, text, code, modified)
        !! The whole content of a small file. A link is no record.
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: code
        integer(int64), intent(out), optional :: modified
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status, closing
        integer(int64) :: got

        text = ''
        if (present(modified)) modified = 0
        call file_open(file, path, OPEN_READ, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        call file_info(file, info, status)
        if (status%ok()) then
            deallocate (text)
            allocate (character(len=info%size) :: text)
            call file_read_at(file, 0_int64, text, info%size, got, status)
            if (status%ok()) text = text(:got)
            if (present(modified)) modified = info%modified
        end if
        call file_close(file, closing)
        code = state_code(status)
    end subroutine read_record

    subroutine remove_record(path, code)
        !! A file that is not there needs no removal.
        character(len=*), intent(in) :: path
        integer, intent(out) :: code
        type(status_t) :: status
        call file_remove(path, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
    end subroutine remove_record

    subroutine next_line(text, line, complete)
        !! Takes the first line away from `text`. `complete` tells whether an end
        !! of line followed it.
        character(len=:), allocatable, intent(inout) :: text
        character(len=:), allocatable, intent(out) :: line
        logical, intent(out), optional :: complete
        integer :: last

        last = index(text, achar(10))
        if (present(complete)) complete = last > 0
        if (last == 0) last = len(text) + 1
        line = text(:last - 1)
        text = text(last + 1:)
    end subroutine next_line

    logical function process_is(number, identity)
        !! Whether the process still runs that had this number and identity.
        integer, intent(in) :: number
        character(len=*), intent(in) :: identity
        character(len=:), allocatable :: now
        type(status_t) :: status

        process_is = .false.
        if (len_trim(identity) == 0) return
        call process_identity(number, now, status)
        if (status%ok()) process_is = now == trim(identity)
    end function process_is

    subroutine own_identity(number, identity, code)
        integer, intent(out) :: number, code
        character(len=:), allocatable, intent(out) :: identity
        type(status_t) :: status
        number = system_process_id()
        call process_identity(number, identity, status)
        code = state_code(status)
    end subroutine own_identity

    subroutine keep_lock(lock)
        !! If this process crashes, the lock stays until the programs that it
        !! started have ended. So the next owner finds none of them.
        type(file_t), intent(in) :: lock
        type(status_t) :: status
        call program_hold(lock, status)
    end subroutine keep_lock

    subroutine let_lock_go(lock)
        type(file_t), intent(in) :: lock
        type(status_t) :: status
        ! The helper that holds a copy closes it some time later.
        call file_unlock(lock, status)
        call program_let_go(lock, status)
    end subroutine let_lock_go

end module fo_gremlin_paths
