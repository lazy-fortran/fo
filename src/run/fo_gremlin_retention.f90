module fo_gremlin_retention
    !! What Gremlin keeps on the disk or in main memory: generations, their users
    !! and the execution views. The status tells it, and old views go when the
    !! whole grows too large.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_cache, only: cache_env_size
    use fo_execution_scratch, only: scratch_state, scratch_release
    use fo_gremlin_paths, only: state_code, safe_name, read_record, process_is, &
        STATE_OK, STATE_NONE, STATE_FAILED, STATE_INVALID
    use fortstd_status, only: status_t, STD_ERR_BUSY
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_lock, &
        file_info, file_set_modified, folder_list, folder_remove_tree, time_now, &
        OPEN_READ_WRITE, CREATE_IF_MISSING, KIND_FILE, KIND_FOLDER
    use fortsched_tiered_store, only: tiered_ram_budget
    implicit none
    private

    public :: gremlin_retention_json, gremlin_trim_cache

    integer(int64), parameter :: SECOND = 1000000000_int64
    ! Entries of folders that one status or one trim looks at.
    integer(int64), parameter :: STATUS_ENTRIES = 2048, TRIM_ENTRIES = 10000000
    integer, parameter :: KNOWN_MAX = 1024

    type :: size_t
        character(len=120) :: id = ''
        integer(int64) :: bytes = 0
    end type size_t

    type :: view_t
        character(len=:), allocatable :: path, lane
        integer(int64) :: bytes = 0, used = 0
    end type view_t

    ! Generations never change, so each is measured once.
    type(size_t), allocatable, save :: known(:)
    integer, save :: n_known = 0

contains

    function gremlin_retention_json(generation_root, views_dir) result(json)
        !! `{"generations":N,"bytes":B,"pinned":P,"owners":O,"views":V,
        !! "view_bytes":VB,"view_bytes_exact":true,"bytes_exact":true}`; zeros
        !! when the paths do not exist yet. generation_root is any published
        !! generation's root. A status is frequent, so large folders give a
        !! lower bound that is marked as inexact.
        character(len=*), intent(in) :: generation_root, views_dir
        character(len=:), allocatable :: json
        integer(int64) :: generations(4), views(2), left_views, left_generations
        character(len=5) :: exact_views, exact_generations
        character(len=300) :: text

        left_views = STATUS_ENTRIES
        left_generations = STATUS_ENTRIES
        call count_generations(trim(generation_root), generations, left_generations)
        call count_views(trim(views_dir), views, left_views)
        exact_views = merge('true ', 'false', left_views > 0)
        exact_generations = merge('true ', 'false', left_generations > 0)
        write (text, '(6(a,i0),4a)') '{"generations":', generations(1), &
            ',"bytes":', generations(2), ',"pinned":', generations(3), &
            ',"owners":', generations(4), ',"views":', views(1), &
            ',"view_bytes":', views(2), ',"view_bytes_exact":', trim(exact_views), &
            ',"bytes_exact":', trim(exact_generations)
        json = trim(text)//'}'
    end function gremlin_retention_json

    subroutine count_generations(root, counts, left)
        !! Number, bytes, pinned and leased ones next to `root`.
        character(len=*), intent(in) :: root
        integer(int64), intent(out) :: counts(4)
        integer(int64), intent(inout) :: left
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i, slash

        counts = 0
        slash = index(root, '/', back=.true.)
        if (slash < 2) return
        call folder_list(root(:slash - 1), names, kinds, status)
        do i = 1, names%n
            associate (id => names%items(i)%s)
                if (kinds(i) /= KIND_FOLDER .or. .not. safe_name(id)) cycle
                counts(1) = counts(1) + 1
                counts(2) = counts(2) + generation_bytes(root(:slash), id, left)
                call file_info(root(:slash)//'.state/'//id//'/pinned', info, status, &
                    follow=.false.)
                if (status%ok()) counts(3) = counts(3) + 1
                if (is_leased(root(:slash)//'.state/'//id)) counts(4) = counts(4) + 1
            end associate
        end do
    end subroutine count_generations

    subroutine count_views(folder, counts, left)
        character(len=*), intent(in) :: folder
        integer(int64), intent(out) :: counts(2)
        integer(int64), intent(inout) :: left
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i

        counts = 0
        if (len(folder) == 0) return
        call folder_list(folder, names, kinds, status)
        do i = 1, names%n
            if (kinds(i) /= KIND_FOLDER) cycle
            counts(1) = counts(1) + 1
            counts(2) = counts(2) + folder_bytes(folder//'/'//names%items(i)%s, left)
        end do
    end subroutine count_views

    recursive integer(int64) function folder_bytes(path, left) result(bytes)
        !! Bytes of all files below. `left` entries may still be visited, and 0
        !! at the end means that some are missing.
        character(len=*), intent(in) :: path
        integer(int64), intent(inout) :: left
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i

        bytes = 0
        call folder_list(path, names, kinds, status)
        do i = 1, names%n
            if (left <= 0) return
            left = left - 1
            if (kinds(i) == KIND_FOLDER) then
                bytes = bytes + folder_bytes(path//'/'//names%items(i)%s, left)
            else if (kinds(i) == KIND_FILE) then
                call file_info(path//'/'//names%items(i)%s, info, status, follow=.false.)
                if (status%ok()) bytes = bytes + info%size
            end if
        end do
    end function folder_bytes

    integer(int64) function generation_bytes(folder, id, left) result(bytes)
        character(len=*), intent(in) :: folder, id
        integer(int64), intent(inout) :: left
        integer :: i

        if (.not. allocated(known)) allocate (known(KNOWN_MAX))
        do i = 1, n_known
            bytes = known(i)%bytes
            if (known(i)%id == id) return
        end do
        bytes = folder_bytes(folder//id, left)
        if (left <= 0 .or. n_known == KNOWN_MAX) return
        n_known = n_known + 1
        known(n_known) = size_t(id, bytes)
    end function generation_bytes

    logical function is_leased(state)
        !! Whoever leases a generation takes its lock under the guard. A guard in
        !! use counts as a lease.
        character(len=*), intent(in) :: state
        type(file_t) :: guard, lease
        type(status_t) :: status

        is_leased = .false.
        call file_open(guard, state//'/guard.lock', OPEN_READ_WRITE, status)
        if (.not. status%ok()) return
        call file_lock(guard, status, wait=.false.)
        is_leased = status%code == STD_ERR_BUSY
        if (.not. is_leased) then
            call file_open(lease, state//'/lease.lock', OPEN_READ_WRITE, status)
            if (status%ok()) then
                call file_lock(lease, status, wait=.false.)
                is_leased = status%code == STD_ERR_BUSY
                call file_close(lease, status)
            end if
        end if
        call file_close(guard, status)
    end function is_leased

    integer function gremlin_trim_cache(generation_root, state_dir, &
            max_bytes, period, min_age) result(removed)
        !! Removes the oldest views of ended lanes when all of Gremlin's files
        !! are larger than max_bytes, until a fifth of that is free. Generations
        !! and journals stay, they have their own rules. At most once in `period`
        !! seconds. The result is negative for an error.
        character(len=*), intent(in) :: generation_root, state_dir
        integer(int64), intent(in), optional :: max_bytes
        integer, intent(in), optional :: period, min_age
        integer(int64) :: limit, total
        integer :: interval, age, code
        character(len=:), allocatable :: state
        type(view_t), allocatable :: views(:)
        logical :: ok, due

        ! Gremlin's share of the user's RAM budget for build caches (fortsched).
        limit = tiered_ram_budget() / 4_int64
        call cache_env_size('FO_GREMLIN_CACHE_MAX_SIZE', limit, ok)
        if (present(max_bytes)) limit = max_bytes
        interval = 300
        age = 3600
        if (present(period)) interval = period
        if (present(min_age)) age = min_age
        removed = 0
        if (limit <= 0) return
        state = folder_above(folder_above(folder_above(trim(state_dir))))
        removed = -STATE_INVALID
        if (len(state) == 0) return
        call start_trim(state//'/.trim-stamp', interval, due, code)
        removed = -code
        if (.not. due) return
        call measure_all(state, trim(generation_root), total, code)
        removed = -code
        if (code /= STATE_OK .or. total <= limit) return
        call find_views(state//'/projects', age, views, code)
        removed = -code
        if (code == STATE_OK) call remove_views(views, total, limit/5*4, removed)
    end function gremlin_trim_cache

    pure function folder_above(path) result(above)
        !! Blank if there is none.
        character(len=*), intent(in) :: path
        character(len=max(0, index(path, '/', back=.true.) - 1)) :: above
        above = path(:len(above))
    end function folder_above

    subroutine start_trim(stamp, period, due, code)
        character(len=*), intent(in) :: stamp
        integer, intent(in) :: period
        logical, intent(out) :: due
        integer, intent(out) :: code
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        integer(int64) :: now

        due = .false.
        code = STATE_OK
        now = time_now()
        call file_info(stamp, info, status)
        if (status%ok() .and. now >= info%modified .and. &
            now - info%modified < period*SECOND) return
        call file_open(file, stamp, OPEN_READ_WRITE, status, CREATE_IF_MISSING)
        code = state_code(status)
        due = code == STATE_OK
        if (code == STATE_NONE) code = STATE_OK     ! no state yet
        if (.not. due) return
        call file_close(file, status)
        call file_set_modified(stamp, now, status)
    end subroutine start_trim

    subroutine measure_all(state, generation_root, total, code)
        character(len=*), intent(in) :: state, generation_root
        integer(int64), intent(out) :: total
        integer, intent(out) :: code
        character(len=:), allocatable :: cache
        integer(int64) :: left

        left = TRIM_ENTRIES
        total = folder_bytes(state, left)
        if (len(generation_root) > 0) then
            cache = folder_above(folder_above(generation_root))
            if (cache /= state) total = total + folder_bytes(cache, left)
        end if
        code = merge(STATE_OK, STATE_FAILED, left > 0)
    end subroutine measure_all

    subroutine find_views(projects, min_age, views, code)
        !! The removable views below PROJECTS/project/lane/views.
        character(len=*), intent(in) :: projects
        integer, intent(in) :: min_age
        type(view_t), allocatable, intent(out) :: views(:)
        integer, intent(out) :: code
        type(string_list_t) :: names, lanes
        type(status_t) :: status
        integer, allocatable :: kinds(:), lane_kinds(:)
        integer :: i, j

        allocate (views(0))
        call folder_list(projects, names, kinds, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
        do i = 1, names%n
            if (kinds(i) /= KIND_FOLDER .or. .not. safe_name(names%items(i)%s)) cycle
            call folder_list(projects//'/'//names%items(i)%s, lanes, lane_kinds, status)
            code = state_code(status)
            do j = 1, lanes%n
                if (code /= STATE_OK) return
                if (lane_kinds(j) /= KIND_FOLDER .or. &
                    .not. safe_name(lanes%items(j)%s)) cycle
                call add_views(projects//'/'//names%items(i)%s//'/'//lanes%items(j)%s, &
                    min_age, views, code)
            end do
            if (code /= STATE_OK) return
        end do
    end subroutine find_views

    subroutine add_views(lane, min_age, views, code)
        !! A lane that still runs needs its views, also those of finished builds,
        !! which later tests use. So does one whose programs may still run, and
        !! views with a damaged scratch reference are left to a person.
        character(len=*), intent(in) :: lane
        integer, intent(in) :: min_age
        type(view_t), allocatable, intent(inout) :: views(:)
        integer, intent(out) :: code
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        type(view_t), allocatable :: found(:)
        type(view_t) :: view
        character(len=:), allocatable :: scratch
        integer, allocatable :: kinds(:)
        integer(int64) :: left, now
        integer :: i

        code = STATE_OK
        if (.not. is_abandoned(lane)) return
        call folder_list(lane//'/views', names, kinds, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
        now = time_now()
        allocate (found(0))
        do i = 1, names%n
            if (kinds(i) /= KIND_FOLDER) cycle
            if (index(names%items(i)%s, 'execution-') /= 1 .and. &
                index(names%items(i)%s, '.building-execution-') /= 1) cycle
            view%path = lane//'/views/'//names%items(i)%s
            view%lane = lane
            call file_info(view%path, info, status, follow=.false.)
            if (state_code(status) == STATE_NONE) cycle
            code = state_code(status)
            if (code /= STATE_OK) return
            call scratch_state(view%path, scratch, code)
            if (code == STATE_NONE) code = STATE_OK
            if (code /= STATE_OK) then
                code = STATE_OK
                return
            end if
            if (now - info%modified < min_age*SECOND) cycle
            left = TRIM_ENTRIES
            view%bytes = folder_bytes(view%path, left)
            view%used = info%modified
            if (left <= 0) then
                code = STATE_FAILED
                return
            end if
            found = [found, view]
        end do
        views = [views, found]
    end subroutine add_views

    logical function is_abandoned(lane)
        !! Whether the owner has ended and left no record of a running program.
        !! Such a record is written before the program starts and removed only
        !! after its last descendant ended.
        character(len=*), intent(in) :: lane
        type(string_list_t) :: groups, records
        type(status_t) :: status
        character(len=:), allocatable :: text
        character(len=128) :: id
        character(len=64) :: start
        integer, allocatable :: kinds(:), other(:)
        integer :: code, pid, ios, i

        is_abandoned = .false.
        call read_record(lane//'/owner', text, code)
        if (code == STATE_OK) then
            read (text, *, iostat=ios) id, pid, start
            if (ios /= 0) return
            if (process_is(pid, start)) return
        else if (code /= STATE_NONE) then
            return
        end if
        call folder_list(lane//'/async-processes', groups, kinds, status)
        if (state_code(status) == STATE_NONE) then
            is_abandoned = .true.
            return
        end if
        if (.not. status%ok()) return
        do i = 1, groups%n
            if (kinds(i) /= KIND_FOLDER) return
            call folder_list(lane//'/async-processes/'//groups%items(i)%s, records, &
                other, status)
            if (state_code(status) == STATE_NONE) cycle
            if (.not. status%ok() .or. records%n > 0) return
        end do
        is_abandoned = .true.
    end function is_abandoned

    subroutine remove_views(views, total, goal, removed)
        !! The oldest first. `removed` is their number or a negative error.
        type(view_t), intent(in) :: views(:)
        integer(int64), intent(inout) :: total
        integer(int64), intent(in) :: goal
        integer, intent(out) :: removed
        type(status_t) :: status
        character(len=:), allocatable :: scratch
        logical :: tried(size(views))
        integer :: i, k, code

        removed = 0
        tried = .false.
        do k = 1, size(views)
            if (total <= goal) return
            i = minloc(views%used, dim=1, mask= .not. tried)
            tried(i) = .true.
            ! A new owner may have come. It never uses an old view, but looks at
            ! all of them when it starts.
            if (.not. is_abandoned(views(i)%lane)) cycle
            call scratch_state(views(i)%path, scratch, code)
            if (code /= STATE_OK) cycle
            call scratch_release(views(i)%path, code)
            if (code == STATE_NONE) cycle       ! another process removed it
            if (code == STATE_OK) then
                call folder_remove_tree(views(i)%path, status)
                code = state_code(status)
            end if
            if (code /= STATE_OK) then
                removed = -code
                return
            end if
            removed = removed + 1
            total = total - views(i)%bytes
        end do
    end subroutine remove_views

end module fo_gremlin_retention
