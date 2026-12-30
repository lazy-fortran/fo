module fo_change_watch
    !! Changes in the folders that a project is built from, for Gremlin and
    !! `fo watch`.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_program, only: event_t, queue_t, queue_close, queue_folder, queue_open, &
        queue_remove, queue_wait, EVENT_CHANGED, EVENT_CLOSED, EVENT_NONE, EVENT_REMOVED, &
        EVENT_RESCAN
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_info, file_info_t, folder_close, folder_exists, folder_open, &
        folder_t, time_steady, KIND_FOLDER
    use fo_gremlin_generation, only: generation_context_t
    use fo_util, only: read_text_file
    use fo_fs, only: fs_realpath
    use fortsched_path, only: path_basename
    implicit none
    private

    integer, parameter :: PATH_LEN = 4096
    integer, parameter, public :: CHANGE_MODIFY = 1
    integer, parameter, public :: CHANGE_DELETE = 3
    !! Folders came, went or changed their names, or changes were lost.
    integer, parameter, public :: CHANGE_RECONCILE = 4

    integer(int64), parameter :: MILLISECOND = 1000000_int64
    !! A reconciliation waits until nothing happens for a while, but not longer
    !! than the second time.
    integer(int64), parameter :: SETTLE = 100 * MILLISECOND, SETTLE_AT_MOST = 500 * MILLISECOND

    character(len=*), parameter :: LEFT_OUT(*) = [character(len=13) :: '.git', '.hg', '.svn', &
        '.bzr', '.gremlin', '.lake', 'node_modules', '__pycache__', '.pytest_cache', &
        '.mypy_cache', '.ruff_cache']

    type :: held_t
        !! What the queue watches for a root: the root, or the next folder above
        !! it that exists.
        integer :: tag = 0
        character(len=:), allocatable :: folder
        character(len=:), allocatable :: output     ! left out in it
        logical :: whole = .false.                  ! the root itself
    end type held_t

    type :: written_t
        character(len=:), allocatable :: path
        type(file_info_t) :: info
    end type written_t

    type, public :: change_watch_t
        type(queue_t) :: queue
        logical :: is_open = .false.
        integer :: capture_count = 0
        character(len=PATH_LEN), allocatable :: roots(:)
        logical, allocatable :: active(:)
        integer :: n_roots = 0
        character(len=PATH_LEN) :: excluded_root = ''
        type(held_t), allocatable :: held(:)
        integer :: last_tag = 0
        logical :: reconciling = .false.
        integer(int64) :: settled = 0, settled_at_most = 0
        type(written_t), allocatable :: written(:)
    end type change_watch_t

    public :: change_watch_init, change_watch_add_root, change_watch_add_context
    public :: change_watch_poll, change_watch_close, change_watch_relevant
    public :: change_watch_mark_self_written

contains

    subroutine change_watch_init(watch, project_root, ierr, message)
        type(change_watch_t), intent(inout) :: watch
        character(len=*), intent(in) :: project_root
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message
        type(status_t) :: status

        if (present(message)) message = ''
        call change_watch_close(watch)
        call queue_open(watch%queue, status)
        call translate(status, project_root, ierr, message)
        if (ierr /= 0) return
        watch%is_open = .true.
        allocate (watch%held(0), watch%written(0), watch%roots(1), watch%active(1))
        watch%roots(1) = canonical_root(project_root)
        watch%active(1) = .true.
        watch%n_roots = 1
        if (len_trim(watch%roots(1)) == 0) then
            ierr = 1
            if (present(message)) message = 'project folder "'//trim(project_root)//'" is missing'
        else
            call hold_roots(watch, ierr, message)
        end if
        if (ierr /= 0) call change_watch_close(watch)
    end subroutine change_watch_init

    subroutine change_watch_add_context(watch, context, ierr, message)
        !! Watches the project and the roots of the context instead of those so
        !! far. The queue keeps what stays, so no change is lost in between.
        type(change_watch_t), intent(inout) :: watch
        type(generation_context_t), intent(in) :: context
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message
        character(len=PATH_LEN) :: root, build_directory
        integer :: i, newline_at

        if (present(message)) message = ''
        ierr = 0
        watch%excluded_root = ''
        watch%active(:) = .false.
        if (watch%n_roots > 0) watch%active(1) = .true.
        if (allocated(context%input_inventory%roots)) then
            do i = 1, context%input_inventory%root_count
                ! Derived configuration is immutable per capture; its authored
                ! CMake inputs and declared dependency roots are watched below.
                if (trim(context%input_inventory%roots(i)%canonical_alias) == &
                    'cmake-context') then
                    build_directory = ''
                    call read_text_file(trim(context%input_inventory%roots(i)% &
                        physical_path)//'/build-directory.txt', build_directory)
                    newline_at = index(build_directory, new_line('a'))
                    if (newline_at > 0) &
                        build_directory = build_directory(:newline_at - 1)
                    if (len_trim(build_directory) > 0) &
                        watch%excluded_root = canonical_or_entry( &
                        trim(watch%roots(1))//'/'//trim(build_directory))
                    cycle
                end if
                root = canonical_or_entry( &
                    context%input_inventory%roots(i)%physical_path)
                if (len_trim(root) > 0) call activate(watch, root)
            end do
        end if
        call hold_roots(watch, ierr, message)
    end subroutine change_watch_add_context

    subroutine change_watch_add_root(watch, path, ierr, message)
        type(change_watch_t), intent(inout) :: watch
        character(len=*), intent(in) :: path
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message

        if (present(message)) message = ''
        call activate(watch, canonical_or_entry(path))
        call hold_roots(watch, ierr, message)
    end subroutine change_watch_add_root

    subroutine activate(watch, root)
        type(change_watch_t), intent(inout) :: watch
        character(len=*), intent(in) :: root
        character(len=PATH_LEN), allocatable :: roots(:)
        logical, allocatable :: active(:)
        integer :: i

        if (len_trim(root) == 0) return
        do i = 1, watch%n_roots
            if (watch%roots(i) == root) then
                watch%active(i) = .true.
                return
            end if
        end do
        allocate (roots(watch%n_roots + 1), active(watch%n_roots + 1))
        roots(:watch%n_roots) = watch%roots(:watch%n_roots)
        active(:watch%n_roots) = watch%active(:watch%n_roots)
        watch%n_roots = watch%n_roots + 1
        roots(watch%n_roots) = root
        active(watch%n_roots) = .true.
        call move_alloc(roots, watch%roots)
        call move_alloc(active, watch%active)
    end subroutine activate

    subroutine hold_roots(watch, ierr, message)
        !! Lets the queue watch exactly the active roots.
        type(change_watch_t), intent(inout) :: watch
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message
        type(held_t), allocatable :: before(:)
        type(held_t) :: wanted
        integer :: i

        ierr = 0
        call move_alloc(watch%held, before)
        allocate (watch%held(watch%n_roots))
        do i = 1, watch%n_roots
            if (watch%active(i)) wanted = wanted_for(watch, i)
            if (.not. watch%active(i)) wanted = held_t()
            if (i <= size(before)) then
                if (same(before(i), wanted)) then
                    watch%held(i) = before(i)
                    before(i)%tag = 0
                    cycle
                end if
            end if
            if (allocated(wanted%folder)) call hold(watch, i, wanted, ierr, message)
            if (ierr /= 0) exit
        end do
        do i = 1, size(before)
            if (before(i)%tag /= 0) call queue_remove(watch%queue, before(i)%tag)
        end do
    end subroutine hold_roots

    function wanted_for(watch, i) result(wanted)
        !! Nothing if another root has this one in it.
        type(change_watch_t), intent(in) :: watch
        integer, intent(in) :: i
        type(held_t) :: wanted
        character(len=:), allocatable :: root, folder, output, other
        integer :: j

        root = trim(watch%roots(i))
        output = trim(watch%excluded_root)
        do j = 1, watch%n_roots
            if (j == i .or. .not. watch%active(j)) cycle
            other = trim(watch%roots(j))
            if (.not. is_below(root, other)) cycle
            if (excluded_path(root(len(other) + 2:))) cycle
            if (is_below(root//'/', output) .and. .not. is_below(other//'/', output)) cycle
            if (folder_exists(other)) return
        end do
        folder = root
        do while (.not. folder_exists(folder) .and. folder /= '/')
            folder = trim(parent_path(folder))
        end do
        wanted%whole = folder == root
        wanted%output = ''
        if (wanted%whole .and. is_below(output, root)) wanted%output = output(len(root) + 2:)
        call move_alloc(folder, wanted%folder)
    end function wanted_for

    logical function is_below(path, folder)
        character(len=*), intent(in) :: path, folder

        is_below = .false.
        if (len(folder) == 0 .or. len(path) <= len(folder) + 1) return
        is_below = path(:len(folder) + 1) == folder//'/'
    end function is_below

    logical function same(a, b)
        type(held_t), intent(in) :: a, b

        same = allocated(a%folder) .eqv. allocated(b%folder)
        if (.not. same .or. .not. allocated(a%folder)) return
        same = a%folder == b%folder .and. a%output == b%output .and. (a%whole .eqv. b%whole)
    end function same

    subroutine hold(watch, i, wanted, ierr, message)
        type(change_watch_t), intent(inout) :: watch
        integer, intent(in) :: i
        type(held_t), intent(in) :: wanted
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message
        type(string_list_t) :: without
        type(folder_t) :: folder
        type(status_t) :: status, closing
        integer :: k

        call without%push('build')
        do k = 1, size(LEFT_OUT)
            call without%push('**/'//trim(LEFT_OUT(k)))
        end do
        if (wanted%output /= '') call without%push(wanted%output)
        watch%last_tag = watch%last_tag + 1
        call folder_open(folder, wanted%folder, status)
        if (status%ok()) then
            if (wanted%whole) then
                ! A file that becomes executable is a change of the sources.
                call queue_folder(watch%queue, folder, watch%last_tag, status, without, &
                    attributes=.true.)
            else
                call queue_folder(watch%queue, folder, watch%last_tag, status, below=.false.)
            end if
            call folder_close(folder, closing)
        end if
        call translate(status, trim(watch%roots(i)), ierr, message)
        if (ierr /= 0) return
        watch%held(i) = wanted
        watch%held(i)%tag = watch%last_tag
    end subroutine hold

    subroutine translate(status, root, ierr, message)
        type(status_t), intent(in) :: status
        character(len=*), intent(in) :: root
        integer, intent(out) :: ierr
        character(len=*), intent(out), optional :: message

        ierr = 0
        if (status%ok()) return
        ierr = int(status%system_error)
        if (ierr == 0) ierr = status%code
        if (.not. present(message)) return
        message = 'initialize declared root "'//root//'": '//status%message
    end subroutine translate

    subroutine change_watch_poll(watch, timeout_ms, changed_path, event_type, &
            got_event, ierr, provider_quiet)
        !! The next change. Changes of folders come as one CHANGE_RECONCILE after
        !! they have settled, which a call without time to wait only notes.
        !! `provider_quiet` says that nothing is waiting to be reported.
        type(change_watch_t), intent(inout) :: watch
        integer, intent(in) :: timeout_ms
        character(len=*), intent(out) :: changed_path
        integer, intent(out) :: event_type
        logical, intent(out) :: got_event
        integer, intent(out) :: ierr
        logical, intent(out), optional :: provider_quiet
        type(event_t) :: event
        type(status_t) :: status
        integer(int64) :: deadline, until
        integer :: attempt

        changed_path = ''
        event_type = 0
        got_event = .false.
        ierr = 0
        if (present(provider_quiet)) provider_quiet = .false.
        deadline = time_steady() + max(0, timeout_ms) * MILLISECOND
        ! A storm of irrelevant changes does not hold the caller for long.
        do attempt = 1, 4096
            until = deadline
            if (watch%reconciling) then
                if (timeout_ms <= 0) return
                until = min(watch%settled, watch%settled_at_most)
                if (time_steady() >= until) then
                    watch%reconciling = .false.
                    call hold_roots(watch, ierr)
                    event_type = CHANGE_RECONCILE
                    got_event = ierr == 0
                    return
                end if
                until = min(until, deadline)
            end if
            call queue_wait(watch%queue, event, status, max(0_int64, until - time_steady()))
            if (.not. status%ok()) then
                call translate(status, trim(watch%roots(1)), ierr)
                return
            end if
            if (event%kind == EVENT_NONE) then
                if (time_steady() < deadline) cycle
                if (present(provider_quiet)) provider_quiet = .not. watch%reconciling
                return
            end if
            call classify(watch, event, changed_path, event_type, ierr)
            if (ierr /= 0) return
            if (event_type == CHANGE_RECONCILE) then
                if (.not. watch%reconciling) watch%settled_at_most = time_steady() + SETTLE_AT_MOST
                watch%settled = time_steady() + SETTLE
                watch%reconciling = .true.
            end if
            if (.not. watch%reconciling .and. event_type /= 0) then
                got_event = .true.
                return
            end if
            changed_path = ''
            event_type = 0
        end do
    end subroutine change_watch_poll

    subroutine classify(watch, event, path, event_type, ierr)
        !! Gives event_type 0 for a change that does not matter.
        type(change_watch_t), intent(inout) :: watch
        type(event_t), intent(in) :: event
        character(len=*), intent(out) :: path
        integer, intent(out) :: event_type, ierr
        integer :: i

        path = ''
        event_type = 0
        ierr = 0
        do i = 1, size(watch%held)
            if (watch%held(i)%tag == event%tag) exit
        end do
        if (i > size(watch%held)) return
        select case (event%kind)
        case (EVENT_CLOSED)
            watch%held(i) = held_t()
            call translate(event%status, trim(watch%roots(i)), ierr)
            event_type = CHANGE_RECONCILE
        case (EVENT_RESCAN)
            event_type = CHANGE_RECONCILE
        case (EVENT_CHANGED, EVENT_REMOVED)
            if (event%text == '') then
                event_type = CHANGE_RECONCILE
                return
            end if
            path = watch%held(i)%folder//'/'//event%text
            if (watch%held(i)%folder == '/') path = '/'//event%text
            if (.not. watch%held(i)%whole .and. path /= watch%roots(i)) then
                ! The next folder on the way to a missing root may be there now.
                if (event%kind == EVENT_CHANGED .and. &
                    is_below(trim(watch%roots(i)), trim(path))) event_type = CHANGE_RECONCILE
                path = ''
                return
            end if
            if (.not. change_watch_relevant(watch, trim(path))) return
            event_type = merge(CHANGE_DELETE, CHANGE_MODIFY, event%kind == EVENT_REMOVED)
            if (is_folder(event)) then
                event_type = CHANGE_RECONCILE
            else if (is_self_written(watch, trim(path))) then
                event_type = 0
            end if
        end select
    end subroutine classify

    logical function is_folder(event)
        type(event_t), intent(in) :: event

        is_folder = event%entry == KIND_FOLDER
        ! Windows does not say what a removed name was. Folders rarely have a
        ! dot in their names, and other files of the build do.
        if (event%entry == 0 .and. event%kind == EVENT_REMOVED) &
            is_folder = index(event%text(index(event%text, '/', back=.true.) + 1:), '.') == 0
    end function is_folder

    logical function is_self_written(watch, path)
        !! Whether the file is as it was when it was marked.
        type(change_watch_t), intent(in) :: watch
        character(len=*), intent(in) :: path
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: i

        is_self_written = .false.
        do i = 1, size(watch%written)
            if (watch%written(i)%path /= path) cycle
            call file_info(path, info, status)
            associate (marked => watch%written(i)%info)
                is_self_written = status%ok() .and. info%id == marked%id .and. &
                    info%size == marked%size .and. info%modified == marked%modified
            end associate
            return
        end do
    end function is_self_written

    subroutine change_watch_mark_self_written(watch, path)
        !! fo wrote this file itself. Its changes so far are not reported.
        type(change_watch_t), intent(inout) :: watch
        character(len=*), intent(in) :: path
        type(written_t), allocatable :: grown(:)
        type(status_t) :: status
        integer :: i

        do i = 1, size(watch%written)
            if (watch%written(i)%path == trim(path)) exit
        end do
        if (i > size(watch%written)) then
            allocate (grown(i))
            grown(:i - 1) = watch%written
            grown(i)%path = trim(path)
            call move_alloc(grown, watch%written)
        end if
        call file_info(trim(path), watch%written(i)%info, status)
    end subroutine change_watch_mark_self_written

    subroutine change_watch_close(watch)
        type(change_watch_t), intent(inout) :: watch
        type(status_t) :: status

        if (watch%is_open) call queue_close(watch%queue, status)
        watch = change_watch_t()
    end subroutine change_watch_close

    logical function change_watch_relevant(watch, path) result(relevant)
        type(change_watch_t), intent(in) :: watch
        character(len=*), intent(in) :: path
        integer :: i, n, m
        character(len=PATH_LEN) :: rel
        logical :: output_path, output_ancestor

        relevant = .false.
        output_path = .false.
        output_ancestor = .false.
        n = len_trim(watch%excluded_root)
        if (n > 0) then
            if (trim(path) == trim(watch%excluded_root)) output_path = .true.
            if (len_trim(path) > n) then
                if (path(:n) == watch%excluded_root(:n)) then
                    if (path(n + 1:n + 1) == '/') output_path = .true.
                end if
            end if
            ! fo creates the missing parents of a relative build root, such as
            ! build_cmake/ for build_cmake/Debug; they are output, not input.
            m = len_trim(path)
            if (m > 0 .and. m < n) then
                if (watch%excluded_root(:m) == path(:m)) then
                    if (watch%excluded_root(m + 1:m + 1) == '/') &
                        output_ancestor = .true.
                end if
            end if
        end if
        do i = 1, watch%n_roots
            if (.not. watch%active(i)) cycle
            if (output_path) then
                n = len_trim(watch%excluded_root)
                if (len_trim(watch%roots(i)) < n) cycle
                if (watch%roots(i)(:n) /= watch%excluded_root(:n)) cycle
                if (len_trim(watch%roots(i)) > n) then
                    if (watch%roots(i)(n + 1:n + 1) /= '/') cycle
                end if
            end if
            n = len_trim(watch%roots(i))
            if (trim(path) == trim(watch%roots(i))) then
                relevant = .true.
                return
            end if
            if (output_ancestor) cycle
            if (len_trim(path) <= n) cycle
            if (path(:n) /= trim(watch%roots(i))) cycle
            if (path(n + 1:n + 1) /= '/') cycle
            rel = path(n + 2:)
            if (excluded_path(trim(rel))) cycle
            relevant = .true.
            return
        end do
    end function change_watch_relevant

    logical function excluded_path(path) result(excluded)
        character(len=*), intent(in) :: path
        integer :: first, last

        excluded = path == 'build'
        if (len(path) > 5) excluded = path(:6) == 'build/'
        first = 1
        do while (first <= len(path) .and. .not. excluded)
            last = index(path(first:)//'/', '/') + first - 2
            excluded = any(LEFT_OUT == path(first:last))
            first = last + 2
        end do
    end function excluded_path

    function parent_path(path) result(parent)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN) :: parent
        integer :: slash

        parent = ''
        slash = index(trim(path), '/', back=.true.)
        if (slash <= 1) then
            parent = '/'
        else
            parent = path(:slash - 1)
        end if
    end function parent_path

    recursive function canonical_or_entry(path) result(root)
        !! Of a missing path the part that exists is resolved.
        character(len=*), intent(in) :: path
        character(len=PATH_LEN) :: root, parent

        root = canonical_root(path)
        if (len_trim(root) > 0 .or. index(trim(path), '/') == 0 .or. path == '/') return
        parent = canonical_or_entry(parent_path(trim(path)))
        if (parent == '/') parent = ''
        root = trim(parent)//'/'//path_basename(trim(path))
    end function canonical_or_entry

    function canonical_root(path) result(root)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN) :: root
        logical :: ok
        integer :: n

        call fs_realpath(path, root, ok)
        if (.not. ok) return
        n = len_trim(root)
        do while (n > 1 .and. root(n:n) == '/')
            root(n:n) = ' '
            n = n - 1
        end do
    end function canonical_root

end module fo_change_watch
