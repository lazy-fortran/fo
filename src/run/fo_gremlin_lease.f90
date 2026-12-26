module fo_gremlin_lease
    !! Leases of a limited resource. Every slot is a file, and who holds its lock
    !! holds the slot.
    !!
    !! The lanes of a user share the slots of the computer. A lane that holds
    !! some offers as many to the programs that it starts, in a scope folder
    !! whose name they inherit. So a program below a lane never takes slots twice.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_fs, only: fs_is_windows, fs_path_is_absolute
    use fo_gremlin_paths, only: state_code, state_message, gremlin_state_base, &
        gremlin_key, private_folders, remove_record, next_line, process_is, &
        own_identity, keep_lock, let_lock_go, STATE_OK, STATE_DENIED, STATE_NONE, &
        STATE_FULL, STATE_BUSY, STATE_INVALID
    use fo_state_files, only: open_locked, publish_text
    use fo_util, only: environment_text
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, &
        file_info, file_is_own, file_read_all, file_read_at, file_write_at, &
        folder_create, folder_list, folder_remove_tree, file_set_permissions, &
        random_name, system_process_id, system_set_variable, system_user_id, &
        OPEN_READ, OPEN_READ_WRITE, MUST_CREATE, KIND_FILE, KIND_FOLDER
    implicit none
    private

    !! Most host work slots one lane can reserve (and the largest host pool).
    integer, parameter, public :: LEASE_GROUP_MAX = 256
    integer, parameter :: PATH_LEN = 4096, SLOTS_MAX = 1024
    character(len=*), parameter :: SCOPE_VARIABLE = 'FO_GREMLIN_ADMISSION_SCOPE'

    type, public :: gremlin_lease_t
        character(len=:), allocatable :: resource
        integer :: slot = -1
        type(file_t) :: lock
        logical :: held = .false.
    end type gremlin_lease_t

    type, public :: gremlin_lease_group_t
        type(gremlin_lease_t) :: members(LEASE_GROUP_MAX)
        integer :: count = 0
        type(file_t) :: authority       ! locked while the scope is open
        logical :: scope_open = .false.
        character(len=PATH_LEN) :: scope = '', previous_scope = ''
        logical :: closing = .false.
    end type gremlin_lease_group_t

    type :: holder_t
        !! The file "authority" of a scope.
        integer :: pid = 0, weight = 0
        character(len=64) :: start = ''
        character(len=16) :: key = ''
    end type holder_t

    public :: gremlin_lease_acquire, gremlin_lease_release
    public :: gremlin_host_lease_acquire_weighted, gremlin_host_lease_release

contains

    subroutine gremlin_lease_acquire(resource, capacity, lease, ierr, message)
        character(len=*), intent(in) :: resource
        integer, intent(in) :: capacity
        type(gremlin_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(gremlin_lease_t) :: slots(1)
        character(len=:), allocatable :: dir

        ierr = STATE_INVALID
        if (capacity >= 1 .and. capacity <= SLOTS_MAX) call gremlin_state_base(dir, ierr)
        if (ierr == STATE_OK) then
            dir = dir//'/fo/gremlin/leases/'//gremlin_key(trim(resource))
            call private_folders(dir, ierr)
        end if
        if (ierr == STATE_OK) call take_slots(dir, resource, capacity, slots, ierr)
        if (ierr == STATE_OK) lease = slots(1)
        message = state_message(ierr)
    end subroutine gremlin_lease_acquire

    subroutine gremlin_lease_release(lease, ierr, message)
        type(gremlin_lease_t), intent(inout) :: lease
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        if (.not. lease%held) then
            ierr = STATE_DENIED
            message = 'resource lease is not held'
            return
        end if
        call free_slot(lease, ierr)
        message = state_message(ierr)
    end subroutine gremlin_lease_release

    subroutine free_slot(lease, code)
        type(gremlin_lease_t), intent(inout) :: lease
        integer, intent(out) :: code
        type(status_t) :: status

        call file_close(lease%lock, status)
        code = state_code(status)
        lease%held = .false.
        lease%slot = -1
    end subroutine free_slot

    subroutine take_slots(dir, resource, capacity, slots, code)
        !! Takes one slot for each element of `slots`, or none. The number of
        !! slots changes only while nobody holds one.
        character(len=*), intent(in) :: dir, resource
        integer, intent(in) :: capacity
        type(gremlin_lease_t), intent(out) :: slots(:)
        integer, intent(out) :: code
        type(file_t) :: config, lock
        type(status_t) :: status
        integer :: i, taken, active, before, ignored

        code = STATE_INVALID
        if (capacity < size(slots) .or. capacity > SLOTS_MAX) return
        call open_locked(config, dir//'/config.lock', status)
        code = state_code(status)
        if (code /= STATE_OK) return
        taken = 0
        active = 0
        call read_capacity(dir, before, code)
        do i = 0, max(before, capacity) - 1
            if (code /= STATE_OK) exit
            call open_locked(lock, slot_name(dir, i), status, wait=.false.)
            if (status%code == STD_ERR_BUSY) then
                active = active + 1
            else if (.not. status%ok()) then
                code = state_code(status)
            else if (i < capacity .and. taken < size(slots)) then
                taken = taken + 1
                slots(taken) = gremlin_lease_t(trim(resource), i, lock, .true.)
            else
                call file_close(lock, status)
            end if
        end do
        if (code == STATE_OK) then
            if (before /= 0 .and. before /= capacity .and. active > 0) then
                code = STATE_BUSY
            else if (taken < size(slots)) then
                code = STATE_FULL
            else if (before /= capacity) then
                call write_capacity(dir, capacity, code)
            end if
        end if
        if (code /= STATE_OK) then
            do i = 1, taken
                call free_slot(slots(i), ignored)
            end do
        end if
        call file_close(config, status)
    end subroutine take_slots

    pure function slot_name(dir, slot) result(name)
        character(len=*), intent(in) :: dir
        integer, intent(in) :: slot
        character(len=len(dir) + 15) :: name
        write (name, '(a,i4.4,a)') dir//'/slot-', slot, '.lock'
    end function slot_name

    subroutine read_capacity(dir, capacity, code)
        !! 0 slots before the first use.
        character(len=*), intent(in) :: dir
        integer, intent(out) :: capacity, code
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: ios

        capacity = 0
        call file_read_all(dir//'/capacity', text, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
        if (code /= STATE_OK .or. len(text) == 0) return
        read (text, *, iostat=ios) capacity
        if (ios /= 0 .or. capacity < 0 .or. capacity > SLOTS_MAX) then
            capacity = 0
            code = STATE_INVALID
        end if
    end subroutine read_capacity

    subroutine write_capacity(dir, capacity, code)
        character(len=*), intent(in) :: dir
        integer, intent(in) :: capacity
        integer, intent(out) :: code
        type(status_t) :: status
        character(len=12) :: number
        write (number, '(i0)') capacity
        call publish_text(dir//'/capacity', trim(number)//achar(10), status)
        code = state_code(status)
    end subroutine write_capacity

    subroutine gremlin_host_lease_acquire_weighted(resource, capacity, weight, &
            group, busy, ierr, message)
        !! Takes `weight` slots of the computer. Below another lane they come
        !! from those that it holds, and are never more.
        character(len=*), intent(in) :: resource
        integer, intent(in) :: capacity, weight
        type(gremlin_lease_group_t), intent(out) :: group
        logical, intent(out) :: busy
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(file_t) :: gate
        type(holder_t) :: parent
        type(status_t) :: status
        character(len=:), allocatable :: base, outer, dir
        character(len=16) :: key
        integer :: slots, wanted, i, ignored
        logical :: below

        busy = .false.
        if (weight < 1 .or. weight > LEASE_GROUP_MAX .or. capacity < weight) then
            ierr = STATE_DENIED
            message = 'invalid host lease capacity or weight'
            return
        end if
        call host_folder(base, ierr)
        message = state_message(ierr)
        if (ierr /= STATE_OK) return
        call remove_dead_scopes(base)
        call environment_text(SCOPE_VARIABLE, outer)
        group%previous_scope = outer
        key = gremlin_key(trim(resource))
        slots = capacity
        wanted = weight
        dir = base//'/fo/gremlin/leases/'//key
        below = .false.
        ! A scope counts only in the domain that it was made in. A program with
        ! another FO_GREMLIN_ADMISSION_DIR, such as a test, does not borrow the
        ! slots of the lane around it.
        if (index(outer, base//'/scopes/') == 1) then
            call open_gate(outer, gate, status)
            below = status%ok()
            if (below) then
                call read_parent(outer, key, parent)
                if (parent%pid > 0) then
                    slots = parent%weight
                    wanted = min(weight, parent%weight)
                    dir = outer//'/children'
                end if
            end if
        end if
        call private_folders(dir, ierr)
        if (ierr == STATE_OK) &
            call take_slots(dir, resource, slots, group%members(:wanted), ierr)
        ! Lanes with different numbers of slots (FO_GREMLIN_HOST_SLOTS) take
        ! turns: the pool keeps its size while anyone holds a slot.
        if (ierr == STATE_BUSY) ierr = STATE_FULL
        if (ierr == STATE_OK) then
            group%count = wanted
            call open_scope(base, key, wanted, group, ierr)
            if (ierr /= STATE_OK) then
                do i = 1, wanted
                    call free_slot(group%members(i), ignored)
                end do
                group%count = 0
            end if
        end if
        if (below) call file_close(gate, status)
        do i = 1, group%count
            call keep_lock(group%members(i)%lock)
        end do
        busy = ierr == STATE_FULL
        message = state_message(ierr)
    end subroutine gremlin_host_lease_acquire_weighted

    subroutine gremlin_host_lease_release(group, ierr, message)
        !! Closes the scope and gives the slots back. While programs in the scope
        !! still hold some of them, `group%closing` is set and nothing is given
        !! back, but no other program can enter.
        type(gremlin_lease_group_t), intent(inout) :: group
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer :: i, code

        message = ''
        call close_scope(group, ierr)
        if (ierr == STATE_FULL) then
            group%closing = .true.
            ierr = STATE_OK
            return
        end if
        if (ierr == STATE_OK) then
            do i = 1, group%count
                if (.not. group%members(i)%held) cycle
                call let_lock_go(group%members(i)%lock)
                call free_slot(group%members(i), code)
                if (ierr == STATE_OK) ierr = code
            end do
            group%count = 0
            group%closing = .false.
        end if
        message = state_message(ierr)
    end subroutine gremlin_host_lease_release

    subroutine host_folder(base, code)
        !! The folder of the slots of this computer. FO_GREMLIN_ADMISSION_DIR
        !! confines lanes to slots of their own, for example those of one test.
        character(len=:), allocatable, intent(out) :: base
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=20) :: user

        call environment_text('FO_GREMLIN_ADMISSION_DIR', base)
        if (len(base) > 0) then
            code = STATE_INVALID
            if (.not. fs_path_is_absolute(base)) return
            call private_folders(base, code)
        else if (fs_is_windows()) then
            call environment_text('LOCALAPPDATA', base)
            code = STATE_NONE
            if (len(base) == 0) return
            base = base//'/fo/gremlin-host-admission'
            call private_folders(base, code)
        else
            write (user, '(i0)') system_user_id()
            base = '/var/tmp/fo-gremlin-admission-'//trim(user)
            call folder_create(base, status, permissions=int(o'700'))
            if (status%ok()) call file_set_permissions(base, int(o'700'), status)
            code = STATE_OK
        end if
        if (code /= STATE_OK) return
        call file_info(base, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (info%kind /= KIND_FOLDER .or. .not. file_is_own(base) .or. &
            (info%permissions /= int(o'700') .and. .not. fs_is_windows())) &
            code = STATE_DENIED
    end subroutine host_folder

    subroutine open_gate(scope, gate, status)
        !! Entering a scope and closing it exclude each other.
        character(len=*), intent(in) :: scope
        type(file_t), intent(out) :: gate
        type(status_t), intent(out) :: status
        type(status_t) :: closing

        call file_open(gate, scope//'/gate', OPEN_READ_WRITE, status)
        if (.not. status%ok()) return
        call file_lock(gate, status)
        if (.not. status%ok()) call file_close(gate, closing)
    end subroutine open_gate

    subroutine read_holder(file, holder, code)
        type(file_t), intent(in) :: file
        type(holder_t), intent(out) :: holder
        integer, intent(out) :: code
        type(status_t) :: status
        character(len=:), allocatable :: text, line
        character(len=16) :: key
        integer(int64) :: got
        integer :: ios

        allocate (character(len=512) :: text)
        call file_read_at(file, 0_int64, text, len(text, int64), got, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        text = text(:got)
        call next_line(text, line)
        read (line, *, iostat=ios) holder%pid, holder%start, holder%weight, key
        if (ios /= 0 .or. holder%pid <= 0 .or. holder%weight < 1 .or. &
            holder%weight > SLOTS_MAX) then
            holder = holder_t()
            code = STATE_INVALID
            return
        end if
        holder%key = repeat('0', 16 - len_trim(key))//key
    end subroutine read_holder

    subroutine read_parent(scope, key, parent)
        !! The living holder of a scope for this resource, number 0 if there is
        !! none. Only it holds the lock of its file, and only what it started
        !! inherits the name of its scope.
        character(len=*), intent(in) :: scope, key
        type(holder_t), intent(out) :: parent
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: code
        logical :: valid

        call file_open(file, scope//'/authority', OPEN_READ, status, follow=.false.)
        if (.not. status%ok()) return
        call file_lock(file, status, wait=.false.)
        valid = status%code == STD_ERR_BUSY
        if (valid) call file_info(file, info, status)
        if (valid) valid = status%ok() .and. info%kind == KIND_FILE .and. &
            file_is_own(file, alone=.true.)
        if (valid) then
            call read_holder(file, parent, code)
            valid = code == STATE_OK .and. parent%key == key .and. &
                parent%pid /= system_process_id()
        end if
        if (.not. valid) parent = holder_t()
        call file_close(file, status)
    end subroutine read_parent

    subroutine open_scope(base, key, weight, group, code)
        !! Offers the slots of `group` to the programs that this one starts.
        character(len=*), intent(in) :: base, key
        integer, intent(in) :: weight
        type(gremlin_lease_group_t), intent(inout) :: group
        integer, intent(out) :: code
        type(file_t) :: gate
        type(status_t) :: status, other
        character(len=:), allocatable :: scope, suffix, start
        character(len=200) :: record
        integer :: pid

        call private_folders(base//'/scopes', code)
        if (code == STATE_OK) call own_identity(pid, start, code)
        if (code /= STATE_OK) return
        call random_name(suffix, status)
        write (record, '(i0)') pid
        scope = base//'/scopes/'//trim(record)//'-'//suffix
        if (len(scope) > PATH_LEN) then
            code = STATE_INVALID
            return
        end if
        if (status%ok()) call folder_create(scope, status, permissions=int(o'700'))
        code = state_code(status)
        if (code /= STATE_OK) return
        call open_locked(gate, scope//'/gate', status)
        if (status%ok()) call file_close(gate, status)
        if (status%ok()) call file_open(group%authority, scope//'/authority', &
            OPEN_READ_WRITE, status, MUST_CREATE, int(o'600'))
        if (status%ok()) then
            ! Older versions of fo expect the second line.
            write (record, '(i0,1x,a,1x,i0,1x,a)') pid, start, weight, &
                key//achar(10)//'-'//achar(10)
            call file_lock(group%authority, status, wait=.false.)
            if (status%ok()) call file_write_at(group%authority, 0_int64, record, &
                len_trim(record, int64), status)
            if (status%ok()) call system_set_variable(SCOPE_VARIABLE, scope, status)
            if (.not. status%ok()) call file_close(group%authority, other)
        end if
        code = state_code(status)
        group%scope_open = code == STATE_OK
        if (group%scope_open) then
            group%scope = scope
        else
            call folder_remove_tree(scope, other)
        end if
    end subroutine open_scope

    subroutine close_scope(group, code)
        !! STATE_FULL while programs in the scope still hold slots.
        type(gremlin_lease_group_t), intent(inout) :: group
        integer, intent(out) :: code
        type(file_t) :: gate
        type(holder_t) :: holder
        type(status_t) :: status
        character(len=:), allocatable :: scope, current

        code = STATE_OK
        if (.not. group%scope_open) return
        scope = trim(group%scope)
        call open_gate(scope, gate, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        call read_holder(group%authority, holder, code)
        if (code == STATE_OK) call remove_record(scope//'/authority', code)
        if (code == STATE_OK) call check_children(scope, holder%weight, code)
        if (code == STATE_OK) then
            call environment_text(SCOPE_VARIABLE, current)
            if (current == scope) then
                if (len_trim(group%previous_scope) > 0) then
                    call system_set_variable(SCOPE_VARIABLE, &
                        trim(group%previous_scope), status)
                else
                    call system_set_variable(SCOPE_VARIABLE, status=status)
                end if
                code = state_code(status)
            end if
        end if
        call file_close(gate, status)
        if (code /= STATE_OK) return
        call file_close(group%authority, status)
        group%scope_open = .false.
        call folder_remove_tree(scope, status)
        code = state_code(status)
    end subroutine close_scope

    subroutine check_children(scope, weight, code)
        !! STATE_FULL if a program holds a slot of the scope.
        character(len=*), intent(in) :: scope
        integer, intent(in) :: weight
        integer, intent(out) :: code
        type(file_t) :: slot
        type(status_t) :: status, closing
        integer :: i

        code = STATE_OK
        do i = 0, weight - 1
            call file_open(slot, slot_name(scope//'/children', i), OPEN_READ_WRITE, status)
            if (status%code == STD_ERR_NOT_FOUND) cycle
            if (status%ok()) then
                call file_lock(slot, status, wait=.false.)
                call file_close(slot, closing)
            end if
            code = state_code(status)
            if (code /= STATE_OK) return
        end do
    end subroutine check_children

    subroutine remove_dead_scopes(base)
        !! A scope is dead if the process in its record has ended, its lock is
        !! free and no program holds one of its slots. Everything unreadable or
        !! foreign stays.
        character(len=*), intent(in) :: base
        type(string_list_t) :: names
        type(file_t) :: authority
        type(holder_t) :: holder
        type(status_t) :: status
        character(len=:), allocatable :: scope
        integer, allocatable :: kinds(:)
        integer :: i, code

        call folder_list(base//'/scopes', names, kinds, status)
        do i = 1, names%n
            scope = base//'/scopes/'//names%items(i)%s
            if (kinds(i) /= KIND_FOLDER .or. names%items(i)%s(1:1) == '.') cycle
            if (.not. file_is_own(scope)) cycle
            call file_open(authority, scope//'/authority', OPEN_READ_WRITE, status, &
                follow=.false.)
            if (.not. status%ok()) cycle
            call read_holder(authority, holder, code)
            if (code == STATE_OK .and. .not. process_is(holder%pid, holder%start)) then
                call file_lock(authority, status, wait=.false.)
                code = state_code(status)
                if (code == STATE_OK) call check_children(scope, holder%weight, code)
                if (code == STATE_OK) call folder_remove_tree(scope, status)
            end if
            call file_close(authority, status)
        end do
    end subroutine remove_dead_scopes

end module fo_gremlin_lease
