module fo_gremlin_generation_lease
    !! Protects published generations from removal. Next to the generation FOLDER/ID
    !! the folder FOLDER/.state/ID holds these files:
    !!
    !! - root, registered: the full name, and that the generation is complete
    !! - lease.lock: locked by everyone who uses the generation
    !! - pinned: keeps it without a user, for a limited time
    !! - pending-root-release: where its content is stored, until that is told
    !! - guard.lock: locked while the others change
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_cache, only: cache_env_size
    use fo_fs, only: fs_path_is_absolute
    use fo_generation_manifest, only: generation_manifest_release
    use fo_gremlin_lease, only: gremlin_lease_t
    use fo_gremlin_paths, only: state_code, state_message, safe_name, private_folders, &
        read_record, remove_record, next_line, STATE_OK, STATE_DENIED, STATE_NONE, &
        STATE_FULL, STATE_BUSY, STATE_CONFLICT, STATE_INVALID
    use fo_state_files, only: open_locked, publish_text
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_info, folder_list, &
        folder_remove_tree, folder_sync, name_resolve, time_now, KIND_FILE, KIND_FOLDER
    use fortsched_immutable_store, only: IMMUTABLE_OK
    implicit none
    private

    integer(int64), parameter :: SECOND = 1000000000_int64

    type :: place_t
        character(len=:), allocatable :: root       ! full name of the generation
        character(len=:), allocatable :: state      ! folder with its files
    end type place_t

    public :: gremlin_generation_register_lease_at
    public :: gremlin_generation_lease_acquire_at
    public :: gremlin_generation_pin_at, gremlin_generation_prune_at
    public :: gremlin_generation_prune_inactive
    public :: generation_mark_release, generation_remove

contains

    subroutine gremlin_generation_register_lease_at(root, lease, ierr, message)
        !! Makes a published generation known and leases it.
        character(len=*), intent(in) :: root
        type(gremlin_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(place_t) :: place
        type(file_t) :: guard
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: recorded

        call find_place(root, place, ierr)
        if (ierr == STATE_OK) call lock_in(place, 'guard.lock', guard, ierr)
        if (ierr == STATE_OK) then
            call check_folder(place%root, info, ierr)
            if (ierr == STATE_OK) call read_root(place%state, recorded, ierr)
            if (ierr == STATE_NONE) then
                call publish_text(place%state//'/root', place%root//achar(10), status)
                ierr = state_code(status)
            else if (ierr == STATE_OK) then
                if (recorded /= place%root) ierr = STATE_CONFLICT
            end if
            if (ierr == STATE_OK .and. .not. is_registered(place)) then
                call publish_text(place%state//'/registered', &
                    'generation-v1'//achar(10), status)
                ierr = state_code(status)
            end if
            if (ierr == STATE_OK) then
                call folder_sync(place%state, status)
                ierr = state_code(status)
            end if
            if (ierr == STATE_OK) call check_folder(place%root, info, ierr)
            if (ierr == STATE_OK) call take_lease(place, root, lease, ierr)
            call file_close(guard, status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_generation_register_lease_at

    subroutine gremlin_generation_lease_acquire_at(root, lease, ierr, message)
        !! Leases a registered generation.
        character(len=*), intent(in) :: root
        type(gremlin_lease_t), intent(out) :: lease
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(place_t) :: place
        type(file_t) :: guard
        type(status_t) :: status

        call find_place(root, place, ierr)
        if (ierr == STATE_OK) call lock_in(place, 'guard.lock', guard, ierr, shared=.true.)
        if (ierr == STATE_OK) then
            ierr = STATE_NONE
            if (is_registered(place)) call take_lease(place, root, lease, ierr)
            call file_close(guard, status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_generation_lease_acquire_at

    subroutine take_lease(place, root, lease, code)
        type(place_t), intent(in) :: place
        character(len=*), intent(in) :: root
        type(gremlin_lease_t), intent(inout) :: lease
        integer, intent(out) :: code
        call lock_in(place, 'lease.lock', lease%lock, code, shared=.true., wait=.false.)
        if (code /= STATE_OK) return
        lease%resource = 'generation:'//trim(root)
        lease%slot = 0
        lease%held = .true.
    end subroutine take_lease

    subroutine gremlin_generation_pin_at(root, pinned, ierr, message)
        character(len=*), intent(in) :: root
        logical, intent(in) :: pinned
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(place_t) :: place
        type(file_t) :: guard
        type(status_t) :: status

        call find_place(root, place, ierr)
        if (ierr == STATE_OK) call lock_in(place, 'guard.lock', guard, ierr)
        if (ierr == STATE_OK) then
            if (.not. is_registered(place)) then
                ierr = STATE_NONE
            else if (pinned) then
                call publish_text(place%state//'/pinned', 'pinned'//achar(10), status)
                ierr = state_code(status)
            else
                call remove_record(place%state//'/pinned', ierr)
                if (ierr == STATE_OK) then
                    call folder_sync(place%state, status)
                    ierr = state_code(status)
                end if
            end if
            call file_close(guard, status)
        end if
        message = state_message(ierr)
    end subroutine gremlin_generation_pin_at

    subroutine gremlin_generation_prune_at(root, ierr, message, pin_grace)
        !! Removes a generation that nobody uses. pin_grace: seconds after which
        !! a pin no longer protects it, absent or negative keeps every pin.
        character(len=*), intent(in) :: root
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer, intent(in), optional :: pin_grace
        type(file_t) :: publication
        type(status_t) :: status
        character(len=:), allocatable :: store, owner
        integer :: slash, grace
        logical :: has_manifest, exists, pending

        ierr = STATE_DENIED
        slash = index(trim(root), '/', back=.true.)
        if (slash < 2 .or. slash >= len_trim(root)) then
            message = 'generation root path is invalid'
            return
        end if
        call open_locked(publication, root(:slash - 1)//'/.locks/'// &
            root(slash + 1:len_trim(root)), status)
        if (.not. status%ok()) then
            message = 'cannot lock generation publication during prune'
            return
        end if
        prune: block
            inquire (file=trim(root), exist=exists)
            call read_pending(root, store, owner, ierr)
            pending = ierr == STATE_OK
            if (.not. pending .and. ierr /= STATE_NONE) then
                message = 'cannot read pending generation root release'
                exit prune
            end if
            if (.not. exists .and. .not. pending) then
                call forget(root, ierr)
                message = state_message(ierr)
                exit prune
            end if
            inquire (file=trim(root)//'/manifest.id', exist=has_manifest)
            if (has_manifest .and. .not. pending) then
                call read_locator(trim(root)//'/store.root', store, ierr)
                if (ierr == STATE_OK) &
                    call read_locator(trim(root)//'/root.owner', owner, ierr)
                if (ierr /= STATE_OK) then
                    ierr = STATE_DENIED
                    message = 'generation manifest is missing its store locator'
                    exit prune
                end if
                call generation_mark_release(root, store, owner, ierr)
                if (ierr /= STATE_OK) then
                    message = 'cannot durably record pending generation root release'
                    exit prune
                end if
                pending = .true.
            end if
            if (exists) then
                grace = -1
                if (present(pin_grace)) grace = pin_grace
                call generation_remove(root, grace, ierr)
                message = state_message(ierr)
                if (ierr /= STATE_OK) exit prune
            end if
            message = ''
            ierr = STATE_OK
            if (pending) call generation_manifest_release(store, &
                root(slash + 1:len_trim(root)), owner, ierr)
            if (ierr /= IMMUTABLE_OK) then
                message = 'generation pruned; pending fortsched root release remains'
                exit prune
            end if
            call forget(root, ierr)
            if (ierr /= STATE_OK) message = 'generation pruned but locator cleanup failed'
        end block prune
        call file_close(publication, status)
    end subroutine gremlin_generation_prune_at

    subroutine generation_remove(root, pin_grace, code)
        !! Removes the folder, STATE_BUSY if somebody uses it or a pin keeps it.
        character(len=*), intent(in) :: root
        integer, intent(in) :: pin_grace
        integer, intent(out) :: code
        type(place_t) :: place
        type(file_t) :: guard, lease
        type(status_t) :: status
        logical :: kept

        call find_place(root, place, code)
        if (code == STATE_OK) call lock_in(place, 'guard.lock', guard, code, wait=.false.)
        if (code == STATE_FULL) code = STATE_BUSY
        if (code /= STATE_OK) return
        code = STATE_DENIED
        if (is_registered(place)) call check_pin(place%state, pin_grace, kept, code)
        if (code == STATE_OK .and. kept) code = STATE_BUSY
        if (code == STATE_OK) then
            call lock_in(place, 'lease.lock', lease, code, wait=.false.)
            if (code == STATE_FULL) code = STATE_BUSY
        end if
        if (code == STATE_OK) then
            call folder_remove_tree(place%root, status)
            code = state_code(status)
            if (code == STATE_OK) call remove_record(place%state//'/registered', code)
            if (code == STATE_OK) call remove_record(place%state//'/pinned', code)
            if (code == STATE_OK) then
                call folder_sync(place%state, status)
                code = state_code(status)
            end if
            call file_close(lease, status)
        end if
        call file_close(guard, status)
    end subroutine generation_remove

    subroutine generation_mark_release(root, store, owner, code)
        !! Notes that the content in `store` shall lose the root `owner`, a
        !! number of 64 hexadecimal digits, once the generation is removed.
        character(len=*), intent(in) :: root, store, owner
        integer, intent(out) :: code
        type(place_t) :: place
        type(file_t) :: guard
        type(status_t) :: status

        call find_place(root, place, code)
        if (code /= STATE_OK) return
        code = STATE_INVALID
        if (.not. fs_path_is_absolute(store) .or. &
            scan(store, achar(10)//achar(13)) > 0 .or. .not. is_owner(trim(owner))) return
        call lock_in(place, 'guard.lock', guard, code)
        if (code /= STATE_OK) return
        code = STATE_NONE
        if (is_registered(place)) then
            call publish_text(place%state//'/pending-root-release', &
                trim(store)//achar(10)//trim(owner)//achar(10), status)
            code = state_code(status)
        end if
        call file_close(guard, status)
    end subroutine generation_mark_release

    subroutine read_pending(root, store, owner, code)
        character(len=*), intent(in) :: root
        character(len=:), allocatable, intent(out) :: store, owner
        integer, intent(out) :: code
        type(place_t) :: place
        character(len=:), allocatable :: text
        logical :: complete

        call find_place(root, place, code)
        if (code == STATE_OK) &
            call read_record(place%state//'/pending-root-release', text, code)
        if (code /= STATE_OK) return
        call next_line(text, store)
        call next_line(text, owner, complete)
        if (.not. complete .or. len(text) > 0 .or. .not. is_owner(owner) .or. &
            .not. fs_path_is_absolute(store)) code = STATE_INVALID
    end subroutine read_pending

    pure logical function is_owner(text)
        character(len=*), intent(in) :: text
        is_owner = len(text) == 64 .and. verify(text, '0123456789abcdef') == 0
    end function is_owner

    subroutine forget(root, code)
        !! Drops the name of a removed generation, whose ID may come back.
        character(len=*), intent(in) :: root
        integer, intent(out) :: code
        type(place_t) :: place
        type(file_t) :: guard
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: recorded

        call find_place(root, place, code)
        if (code == STATE_OK) call lock_in(place, 'guard.lock', guard, code)
        if (code /= STATE_OK) return
        call read_root(place%state, recorded, code)
        if (code == STATE_OK) then
            if (recorded /= place%root) code = STATE_CONFLICT
        end if
        if (code == STATE_OK) then
            call file_info(place%root, info, status, follow=.false.)
            code = state_code(status)
            if (code == STATE_OK) then
                code = STATE_BUSY
            else if (code == STATE_NONE) then
                code = STATE_OK
            end if
        end if
        if (code == STATE_OK) &
            call remove_record(place%state//'/pending-root-release', code)
        if (code == STATE_OK) call remove_record(place%state//'/root', code)
        if (code == STATE_OK) then
            call folder_sync(place%state, status)
            code = state_code(status)
        end if
        call file_close(guard, status)
    end subroutine forget

    subroutine gremlin_generation_prune_inactive(anchor, ierr, message, min_age, &
            pin_grace, pruned)
        !! Removes some of the unused generations next to `anchor`. Pins of
        !! stopped or abandoned lanes expire after pin_grace seconds (default
        !! FO_GREMLIN_PIN_GRACE, 7 days). Live lanes hold a lease.
        character(len=*), intent(in) :: anchor
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer, intent(in), optional :: min_age, pin_grace
        integer, intent(out), optional :: pruned
        type(string_list_t) :: roots
        character(len=len(message)) :: detail
        integer(int64) :: env_grace
        integer :: age, grace, i, status, removed
        logical :: ok

        age = 60
        if (present(min_age)) age = min_age
        env_grace = 7_int64 * 86400_int64
        call cache_env_size('FO_GREMLIN_PIN_GRACE', env_grace, ok)
        grace = int(min(env_grace, int(huge(grace), int64)))
        if (present(pin_grace)) grace = pin_grace
        removed = 0
        if (present(pruned)) pruned = 0
        call find_inactive(anchor, age, grace, roots, ierr)
        message = ''
        if (ierr /= STATE_OK) then
            message = 'cannot list inactive generations: '//state_message(ierr)
            return
        end if
        do i = 1, roots%n
            call gremlin_generation_prune_at(roots%items(i)%s, status, detail, grace)
            if (status == STATE_OK) removed = removed + 1
            if (present(pruned)) pruned = removed
            if (status == STATE_OK .or. status == STATE_NONE .or. &
                status == STATE_BUSY) cycle
            if (ierr == STATE_OK) then
                ierr = status
                message = 'cannot prune inactive generation '//roots%items(i)%s//': '// &
                    trim(detail)
            end if
        end do
    end subroutine gremlin_generation_prune_inactive

    subroutine find_inactive(anchor, min_age, pin_grace, roots, code)
        !! At most 8 generations that look unused for min_age seconds. Their
        !! removal checks each again under its guard.
        character(len=*), intent(in) :: anchor
        integer, intent(in) :: min_age, pin_grace
        type(string_list_t), intent(out) :: roots
        integer, intent(out) :: code
        integer, parameter :: LIMIT = 8
        type(place_t) :: place
        type(string_list_t) :: names
        type(file_t) :: lease
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: folder, recorded
        integer, allocatable :: kinds(:)
        integer :: i, error
        logical :: kept

        call find_place(anchor, place, code)
        if (code /= STATE_OK) return
        folder = place%root(:index(place%root, '/', back=.true.) - 1)
        call folder_list(folder//'/.state', names, kinds, status)
        code = state_code(status)
        do i = 1, names%n
            if (roots%n == LIMIT) exit
            if (kinds(i) /= KIND_FOLDER .or. .not. safe_name(names%items(i)%s)) cycle
            place%root = folder//'/'//names%items(i)%s
            place%state = folder//'/.state/'//names%items(i)%s
            call file_info(place%state//'/registered', info, status, follow=.false.)
            if (status%ok() .and. info%kind == KIND_FILE) then
                if (time_now() - info%modified < min_age*SECOND) cycle
            else
                call file_info(place%state//'/pending-root-release', info, status, &
                    follow=.false.)
                if (.not. status%ok() .or. info%kind /= KIND_FILE) cycle
            end if
            call check_pin(place%state, pin_grace, kept, error)
            if (error /= STATE_OK .or. kept) cycle
            call read_root(place%state, recorded, error)
            if (error /= STATE_OK) cycle
            if (recorded /= place%root) cycle
            call lock_in(place, 'lease.lock', lease, error, wait=.false.)
            if (error /= STATE_OK) cycle
            call file_close(lease, status)
            call roots%push(place%root)
        end do
    end subroutine find_inactive

    subroutine check_pin(state, grace, kept, code)
        !! Whether the generation is pinned. A pin outlives its lane only for
        !! `grace` seconds, forever if negative, so that stopped and abandoned
        !! lanes do not keep generations.
        character(len=*), intent(in) :: state
        integer, intent(in) :: grace
        logical, intent(out) :: kept
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(state//'/pinned', info, status, follow=.false.)
        code = state_code(status)
        kept = code == STATE_OK .and. (grace < 0 .or. &
            time_now() - info%modified < grace*SECOND)
        if (code == STATE_NONE) code = STATE_OK
    end subroutine check_pin

    subroutine find_place(root, place, code)
        !! The generation may be gone, but not the folder that it was in.
        character(len=*), intent(in) :: root
        type(place_t), intent(out) :: place
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: slash

        code = STATE_INVALID
        slash = index(root, '/', back=.true.)
        if (.not. fs_path_is_absolute(root)) return
        if (.not. safe_name(root(slash + 1:len_trim(root)))) return
        call name_resolve(trim(root), place%root, status)
        code = state_code(status)
        if (code == STATE_OK) then
            call check_folder(place%root, info, code)
        else if (code == STATE_NONE) then
            call name_resolve(root(:slash - 1), place%root, status)
            code = state_code(status)
            place%root = place%root//root(slash:len_trim(root))
        end if
        if (code /= STATE_OK) return
        slash = index(place%root, '/', back=.true.)
        if (.not. safe_name(place%root(slash + 1:))) then
            code = STATE_INVALID
            return
        end if
        place%state = place%root(:slash)//'.state'//place%root(slash:)
        call private_folders(place%state, code)
    end subroutine find_place

    subroutine check_folder(root, info, code)
        !! A published generation is a folder that nobody may write to.
        character(len=*), intent(in) :: root
        type(file_info_t), intent(out) :: info
        integer, intent(out) :: code
        type(status_t) :: status

        call file_info(root, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (info%kind /= KIND_FOLDER .or. iand(info%permissions, int(o'222')) /= 0) &
            code = STATE_DENIED
    end subroutine check_folder

    logical function is_registered(place)
        type(place_t), intent(in) :: place
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: code

        is_registered = .false.
        call read_root(place%state, text, code)
        if (code /= STATE_OK) return
        if (text /= place%root) return
        call name_resolve(place%root, text, status)
        if (.not. status%ok()) return
        if (text /= place%root) return
        call check_folder(place%root, info, code)
        if (code /= STATE_OK) return
        call file_info(place%state//'/registered', info, status, follow=.false.)
        is_registered = status%ok() .and. info%kind == KIND_FILE
    end function is_registered

    subroutine read_root(state, root, code)
        character(len=*), intent(in) :: state
        character(len=:), allocatable, intent(out) :: root
        integer, intent(out) :: code
        character(len=:), allocatable :: text
        logical :: complete

        call read_record(state//'/root', text, code)
        if (code /= STATE_OK) return
        call next_line(text, root, complete)
        if (.not. complete .or. len(root) == 0 .or. len(text) > 0) code = STATE_INVALID
    end subroutine read_root

    subroutine lock_in(place, name, file, code, shared, wait)
        type(place_t), intent(in) :: place
        character(len=*), intent(in) :: name
        type(file_t), intent(out) :: file
        integer, intent(out) :: code
        logical, intent(in), optional :: shared, wait
        type(status_t) :: status
        call open_locked(file, place%state//'/'//name, status, shared, wait)
        code = state_code(status)
    end subroutine lock_in

    subroutine read_locator(path, value, code)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: value
        integer, intent(out) :: code
        character(len=:), allocatable :: text

        call read_record(path, text, code)
        if (code /= STATE_OK) return
        call next_line(text, value)
        if (len_trim(value) == 0 .or. scan(value, achar(0)//achar(13)) > 0) &
            code = STATE_INVALID
    end subroutine read_locator

end module fo_gremlin_generation_lease
