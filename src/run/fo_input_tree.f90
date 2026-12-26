module fo_input_tree
    !! Lists, copies and freezes the folders whose files are inputs of a build.
    !! No operation leaves its folder through a symbolic link, except in the
    !! headers of a system (TREE_SYSTEM).
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_fs, only: fs_is_windows, fs_parent_path, fs_path_is_absolute
    use fo_gremlin_paths, only: state_code, STATE_OK, STATE_NONE, STATE_CONFLICT, &
        STATE_DENIED, STATE_INVALID, STATE_BUSY
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, folder_t, file_info_t, file_open, file_close, &
        file_info, file_exists, file_copy, file_set_permissions, folder_open, &
        folder_close, folder_list, folder_create, link_read, link_create, &
        OPEN_READ, KIND_FILE, KIND_FOLDER, KIND_LINK
    implicit none
    private

    ! What a list leaves out besides version control and foreign caches.
    integer, parameter, public :: TREE_FOLDER = 0       ! nothing, part of a project
    integer, parameter, public :: TREE_SOURCES = 1         ! build
    integer, parameter, public :: TREE_PROJECT = 2      ! build, caches and logs
    integer, parameter, public :: TREE_CMAKE = 3        ! and build folders of CMake
    integer, parameter, public :: TREE_PART = 4         ! caches
    integer, parameter, public :: TREE_SYSTEM = 5       ! as TREE_CMAKE, follows links

    integer, parameter :: PATH_MAX = 4090, LINKS_MAX = 40
    integer, parameter :: ANY_EXECUTE = int(o'111')

    type, public :: input_tree_t
        !! Every folder comes before its content.
        type(string_list_t) :: paths, targets       ! targets of links, else blank
        integer, allocatable :: kinds(:)            ! KIND_...
    end type input_tree_t

    type :: walk_t
        type(folder_t) :: root
        integer :: rule = TREE_FOLDER
        character(len=:), allocatable :: except     ! a folder to leave out
        character(len=:), allocatable :: to         ! copies go there, blank for none
    end type walk_t

    ! For tests of the cost of a copy.
    integer(int64), save :: copied_bytes = 0
    integer, save :: shared_files = 0

    public :: tree_list, tree_copy, tree_freeze, tree_copy_cost
    public :: input_open, input_copy, input_copy_unchanged, input_link
    public :: missing_folder

contains

    subroutine tree_list(root, rule, tree, code, except)
        character(len=*), intent(in) :: root
        integer, intent(in) :: rule
        type(input_tree_t), intent(out) :: tree
        integer, intent(out) :: code
        character(len=*), intent(in), optional :: except
        type(walk_t) :: walk

        walk%rule = rule
        walk%except = ''
        if (present(except)) walk%except = except
        walk%to = ''
        call walk_root(walk, root, tree, code)
    end subroutine tree_list

    subroutine tree_copy(root, to, code)
        !! Copies share the blocks of the disk if the file system can do that.
        !! They can be made again, so they are not forced to the disk.
        character(len=*), intent(in) :: root, to
        integer, intent(out) :: code
        type(walk_t) :: walk
        type(input_tree_t) :: tree
        type(status_t) :: status

        call folder_create(to, status, parents=.true.)
        code = state_code(status)
        if (code /= STATE_OK) return
        walk%rule = TREE_SOURCES
        walk%except = ''
        walk%to = to
        call walk_root(walk, root, tree, code)
    end subroutine tree_copy

    subroutine walk_root(walk, root, tree, code)
        type(walk_t), intent(inout) :: walk
        character(len=*), intent(in) :: root
        type(input_tree_t), intent(out) :: tree
        integer, intent(out) :: code
        type(status_t) :: status
        integer(int64) :: none(2, 0)

        allocate (tree%kinds(64))
        call folder_open(walk%root, root, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        call walk_folder(walk, walk%root, '', none, tree, code)
        call folder_close(walk%root, status)
    end subroutine walk_root

    recursive subroutine walk_folder(walk, folder, path, above, tree, code)
        type(walk_t), intent(in) :: walk
        type(folder_t), intent(in) :: folder
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: above(:, :)   ! device and number
        type(input_tree_t), intent(inout) :: tree
        integer, intent(out) :: code
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: name, child
        integer, allocatable :: kinds(:)
        integer(int64), allocatable :: chain(:, :)
        integer :: i, kind, n

        code = STATE_OK
        ! Only links can lead back to a folder above.
        chain = above
        if (walk%rule == TREE_SYSTEM) then
            call file_info('.', info, status, at=folder)
            code = state_code(status)
            if (code /= STATE_OK) return
            do i = 1, size(above, 2)
                if (all(above(:, i) == [info%device, info%id])) code = STATE_CONFLICT
            end do
            if (code /= STATE_OK) return
            chain = reshape([above, info%device, info%id], [2, size(above, 2) + 1])
        end if
        if (path /= '' .and. (walk%rule == TREE_CMAKE .or. walk%rule == TREE_SYSTEM)) then
            if (file_exists('CMakeCache.txt', at=folder)) return
        end if
        call folder_list('.', names, kinds, status, at=folder)
        code = state_code(status)
        if (code /= STATE_OK) return
        ! The kind goes with the name through the sorting. No name has such a
        ! character, and it is smaller than all others.
        do i = 1, names%n
            names%items(i)%s = names%items(i)%s//achar(kinds(i))
        end do
        call names%sort()
        do i = 1, names%n
            n = len(names%items(i)%s) - 1
            name = names%items(i)%s(:n)
            if (is_left_out(path == '', name, walk%rule)) cycle
            child = name
            if (path /= '') child = path//'/'//name
            if (walk%except /= '' .and. child == walk%except) cycle
            kind = iachar(names%items(i)%s(n + 1:))
            if (kind == KIND_LINK .and. walk%rule == TREE_SYSTEM) then
                call file_info(name, info, status, at=folder)
                if (.not. status%ok()) cycle    ! leads nowhere, is not used
                kind = info%kind
            end if
            if (.not. is_usable(child)) then
                code = STATE_INVALID
                return
            end if
            select case (kind)
            case (KIND_FOLDER)
                call walk_child(walk, folder, name, child, chain, tree, code)
            case (KIND_LINK)
                call add_link(walk, folder, name, child, tree, code)
            case (KIND_FILE)
                call add_item(tree, child, KIND_FILE, '')
                if (walk%to /= '') then
                    call copy_file(name, walk%to//'/'//child, code, at=folder)
                end if
            case default
                code = STATE_INVALID
            end select
            if (code /= STATE_OK) return
        end do
    end subroutine walk_folder

    recursive subroutine walk_child(walk, folder, name, path, above, tree, code)
        type(walk_t), intent(in) :: walk
        type(folder_t), intent(in) :: folder
        character(len=*), intent(in) :: name, path
        integer(int64), intent(in) :: above(:, :)
        type(input_tree_t), intent(inout) :: tree
        integer, intent(out) :: code
        type(folder_t) :: child
        type(status_t) :: status

        call folder_open(child, name, status, at=folder, follow=walk%rule == TREE_SYSTEM)
        code = state_code(status)
        if (code /= STATE_OK) return
        call add_item(tree, path, KIND_FOLDER, '')
        if (walk%to /= '') then
            call folder_create(walk%to//'/'//path, status, parents=.true.)
            code = state_code(status)
        end if
        if (code == STATE_OK) call walk_folder(walk, child, path, above, tree, code)
        call folder_close(child, status)
    end subroutine walk_child

    subroutine add_link(walk, folder, name, path, tree, code)
        !! A link must lead to a file of the same tree. CMake says later which
        !! files it uses, so other links are ignored there.
        type(walk_t), intent(in) :: walk
        type(folder_t), intent(in) :: folder
        character(len=*), intent(in) :: name, path
        type(input_tree_t), intent(inout) :: tree
        integer, intent(out) :: code
        character(len=:), allocatable :: target
        type(status_t) :: status

        call link_read(name, target, status, at=folder)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (len(target) > PATH_MAX) then
            code = STATE_INVALID
            return
        end if
        call check_link(walk, path, target, code)
        if (code /= STATE_OK) then
            if (walk%rule == TREE_CMAKE) code = STATE_OK
            return
        end if
        call add_item(tree, path, KIND_LINK, target)
        if (walk%to == '') return
        call link_create(target, walk%to//'/'//path, status)
        code = state_code(status)
    end subroutine add_link

    subroutine check_link(walk, path, target, code)
        type(walk_t), intent(in) :: walk
        character(len=*), intent(in) :: path, target
        integer, intent(out) :: code
        character(len=:), allocatable :: now, next, text
        type(folder_t) :: folder
        type(file_info_t) :: info
        type(status_t) :: status, closing
        integer :: i, slash

        now = path
        text = target
        do i = 1, LINKS_MAX
            call resolve(now, text, next, code)
            if (code /= STATE_OK) return
            code = STATE_DENIED
            if (is_path_left_out(next, walk%rule)) return
            slash = index(next, '/', back=.true.)
            call open_below(walk%root, next(:max(slash - 1, 0)), .false., folder, status)
            code = state_code(status)
            if (code /= STATE_OK) return
            call file_info(next(slash + 1:), info, status, at=folder, follow=.false.)
            if (status%ok() .and. info%kind == KIND_LINK) &
                call link_read(next(slash + 1:), text, status, at=folder)
            call folder_close(folder, closing)
            code = state_code(status)
            if (code /= STATE_OK .or. info%kind == KIND_FILE) return
            code = STATE_INVALID
            if (info%kind /= KIND_LINK) return
            now = next
        end do
    end subroutine check_link

    subroutine resolve(link, target, path, code)
        !! The path within the tree that a link leads to.
        character(len=*), intent(in) :: link, target
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: code
        character(len=:), allocatable :: rest
        integer :: slash

        path = ''
        code = STATE_DENIED
        if (target == '' .or. is_outside_name(target) .or. &
            index(target//'/', ' /') > 0) return
        path = link(:max(index(link, '/', back=.true.) - 1, 0))
        rest = target//'/'
        do while (len(rest) > 0)
            slash = index(rest, '/')
            select case (rest(:slash - 1))
            case ('', '.')
            case ('..')
                if (path == '') return
                path = path(:max(index(path, '/', back=.true.) - 1, 0))
            case default
                if (path /= '') path = path//'/'
                path = path//rest(:slash - 1)
            end select
            rest = rest(slash + 1:)
        end do
        if (path /= '') code = STATE_OK
    end subroutine resolve

    logical function is_outside_name(path)
        !! On Windows a path can also leave the tree with "\" or a drive.
        character(len=*), intent(in) :: path
        is_outside_name = fs_path_is_absolute(path) .or. index(path, '/') == 1
        if (fs_is_windows()) is_outside_name = is_outside_name .or. scan(path, '\:') > 0
    end function is_outside_name

    subroutine open_below(root, path, follow, folder, status)
        !! Opens the folders of the path one by one, so none can be exchanged for
        !! a link in the meantime.
        type(folder_t), intent(in) :: root
        character(len=*), intent(in) :: path
        logical, intent(in) :: follow
        type(folder_t), intent(out) :: folder
        type(status_t), intent(out) :: status
        type(folder_t) :: next
        type(file_info_t) :: info
        type(status_t) :: closing
        character(len=:), allocatable :: rest
        integer :: slash

        call folder_open(folder, '.', status, at=root)
        rest = path
        do while (status%ok() .and. len(rest) > 0)
            slash = index(rest//'/', '/')
            call folder_open(next, rest(:slash - 1), status, at=folder, follow=follow)
            ! The system also says "not found" for a file in place of the folder.
            if (status%code == STD_ERR_NOT_FOUND) then
                call file_info(rest(:slash - 1), info, closing, at=folder, follow=.false.)
                if (closing%ok()) status = status_fail(STD_ERR_ARGUMENT, &
                    'open folder '//path//': something else is in the way')
            end if
            call folder_close(folder, closing)
            folder = next
            rest = rest(slash + 1:)
        end do
    end subroutine open_below

    subroutine add_item(tree, path, kind, target)
        type(input_tree_t), intent(inout) :: tree
        character(len=*), intent(in) :: path, target
        integer, intent(in) :: kind
        integer, allocatable :: grown(:)

        call tree%paths%push(path)
        call tree%targets%push(target)
        if (tree%paths%n > size(tree%kinds)) then
            allocate (grown(2*size(tree%kinds)))
            grown(:size(tree%kinds)) = tree%kinds
            call move_alloc(grown, tree%kinds)
        end if
        tree%kinds(tree%paths%n) = kind
    end subroutine add_item

    pure logical function is_usable(path)
        !! Lists of inputs have one path in a line and no blanks at the end.
        character(len=*), intent(in) :: path
        is_usable = len(path) <= PATH_MAX .and. scan(path, achar(10)//achar(13)) == 0 &
            .and. index(path//'/', ' /') == 0
    end function is_usable

    pure logical function is_left_out(top, name, rule)
        logical, intent(in) :: top      ! whether the root contains it
        character(len=*), intent(in) :: name
        integer, intent(in) :: rule

        is_left_out = .true.
        ! Trailing blanks do not count in a comparison.
        if (len_trim(name) == len(name)) then
            select case (name)
            case ('.git', '.hg', '.svn', '.bzr', '.gremlin')
                return
                ! Never inputs of Fortran, and one .lake can hold gigabytes.
            case ('.lake', 'node_modules', '__pycache__', '.pytest_cache', &
                    '.mypy_cache', '.ruff_cache')
                return
            case ('.cache', '.venv')
                if (rule >= TREE_PROJECT) return
            case ('.fo-cmake')
                if (top .and. (rule == TREE_CMAKE .or. rule == TREE_SYSTEM)) return
            case ('build')
                if (top .and. rule /= TREE_FOLDER .and. rule /= TREE_PART) return
            case ('cache', 'caches', 'session', 'sessions', 'log', 'logs')
                if (top .and. rule >= TREE_PROJECT .and. rule /= TREE_PART) return
            end select
        end if
        is_left_out = .false.
    end function is_left_out

    pure logical function is_path_left_out(path, rule)
        character(len=*), intent(in) :: path
        integer, intent(in) :: rule
        integer :: first, slash

        first = 1
        do
            slash = index(path(first:)//'/', '/')
            is_path_left_out = is_left_out(first == 1, path(first:first + slash - 2), rule)
            first = first + slash
            if (is_path_left_out .or. first > len(path)) return
        end do
    end function is_path_left_out

    subroutine copy_file(from, to, code, at, permissions, share, shared)
        character(len=*), intent(in) :: from, to
        integer, intent(out) :: code
        type(folder_t), intent(in), optional :: at
        integer, intent(in), optional :: permissions
        logical, intent(in), optional :: share
        logical, intent(out), optional :: shared
        type(file_info_t) :: info
        type(status_t) :: status
        logical :: may_share, did_share

        may_share = .true.
        if (present(share)) may_share = share
        call file_copy(from, to, status, at=at, permissions=permissions, &
            share=may_share, shared=did_share)
        if (present(shared)) shared = did_share
        if (status%ok() .and. did_share) then
            !$omp atomic
            shared_files = shared_files + 1
        else if (status%ok()) then
            call file_info(to, info, status)
            !$omp atomic
            copied_bytes = copied_bytes + info%size
        end if
        code = state_code(status)
    end subroutine copy_file

    subroutine tree_copy_cost(reset, bytes, shared)
        integer(int64), intent(out) :: bytes
        logical, intent(in) :: reset
        integer, intent(out) :: shared
        bytes = copied_bytes
        shared = shared_files
        if (.not. reset) return
        copied_bytes = 0
        shared_files = 0
    end subroutine tree_copy_cost

    recursive subroutine tree_freeze(path, code)
        !! Takes the permission to write from a file or from a folder and all in it.
        character(len=*), intent(in) :: path
        integer, intent(out) :: code
        type(string_list_t) :: names
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i, frozen

        call file_info(path, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK .or. info%kind == KIND_LINK) return
        frozen = int(o'444')
        if (iand(info%permissions, ANY_EXECUTE) /= 0) frozen = int(o'555')
        if (info%kind == KIND_FOLDER) then
            frozen = int(o'555')
            call folder_list(path, names, kinds, status)
            code = state_code(status)
            do i = 1, names%n
                if (code /= STATE_OK) return
                call tree_freeze(path//'/'//names%items(i)%s, code)
            end do
        else if (info%kind /= KIND_FILE) then
            code = STATE_INVALID
        end if
        if (code /= STATE_OK .or. info%permissions == frozen) return
        call file_set_permissions(path, frozen, status)
        code = state_code(status)
    end subroutine tree_freeze

    subroutine input_open(root, path, device, id, follow, file, code)
        !! Opens a file of a root that still is the folder that was listed. The
        !! root itself may be a link, as in a dependency of fpm by path.
        character(len=*), intent(in) :: root, path
        integer(int64), intent(in) :: device, id
        logical, intent(in) :: follow
        type(file_t), intent(out) :: file
        integer, intent(out) :: code
        type(folder_t) :: place, folder
        type(file_info_t) :: info
        type(status_t) :: status, closing
        integer :: slash

        code = STATE_INVALID
        if (path == '' .or. is_outside_name(path) .or. &
            index('/'//path//'/', '/../') > 0 .or. &
            index('/'//path//'/', '/./') > 0 .or. index(path//'/', '//') > 0) return
        call folder_open(place, root, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        call file_info('.', info, status, at=place)
        code = state_code(status)
        if (code == STATE_OK .and. (info%device /= device .or. info%id /= id)) &
            code = STATE_BUSY
        if (code == STATE_OK) then
            slash = index(path, '/', back=.true.)
            call open_below(place, path(:max(slash - 1, 0)), follow, folder, status)
            code = state_code(status)
        end if
        if (code == STATE_OK) then
            call file_open(file, path(slash + 1:), OPEN_READ, status, at=folder, &
                follow=follow)
            code = state_code(status)
            call folder_close(folder, closing)
        end if
        call folder_close(place, closing)
        if (code /= STATE_OK) return
        call file_info(file, info, status)
        code = state_code(status)
        if (code == STATE_OK .and. info%kind /= KIND_FILE) code = STATE_INVALID
        if (code /= STATE_OK) call file_close(file, closing)
    end subroutine input_open

    subroutine input_copy(from, to, writable, code)
        !! Copies one file to a new name. The blocks are not shared: macOS would
        !! report that as a change of `from`.
        character(len=*), intent(in) :: from, to
        logical, intent(in) :: writable
        integer, intent(out) :: code
        type(file_info_t) :: before, after
        type(status_t) :: status
        integer :: permissions

        call file_info(from, before, status, follow=.false.)
        code = state_code(status)
        if (code == STATE_OK .and. before%kind /= KIND_FILE) code = STATE_INVALID
        if (code == STATE_OK .and. file_exists(to)) code = STATE_CONFLICT
        if (code == STATE_OK) call create_parent(to, code)
        if (code /= STATE_OK) return
        permissions = iand(before%permissions, not(int(o'222')))
        if (writable) permissions = ior(before%permissions, int(o'200'))
        call copy_file(from, to, code, permissions=permissions, share=.false.)
        if (code /= STATE_OK) return
        call file_info(from, after, status, follow=.false.)
        if (.not. status%ok() .or. .not. is_same(before, after)) code = STATE_BUSY
    end subroutine input_copy

    subroutine input_copy_unchanged(from, to, before, executable, shared, code)
        !! Copies a file without the permission to write. STATE_BUSY if it is not
        !! the file `before`, whose content the caller has checked.
        character(len=*), intent(in) :: from, to
        type(file_info_t), intent(in) :: before
        logical, intent(in) :: executable
        logical, intent(out) :: shared
        integer, intent(out) :: code
        type(file_info_t) :: now
        type(status_t) :: status

        shared = .false.
        call file_info(from, now, status, follow=.false.)
        code = state_code(status)
        if (code == STATE_OK .and. now%kind /= KIND_FILE) code = STATE_INVALID
        if (code /= STATE_OK) return
        code = STATE_BUSY
        if (.not. is_same(before, now)) return
        call copy_file(from, to, code, shared=shared, &
            permissions=merge(int(o'555'), int(o'444'), executable))
        if (code /= STATE_OK) return
        call file_info(from, now, status, follow=.false.)
        if (.not. status%ok() .or. .not. is_same(before, now)) code = STATE_BUSY
    end subroutine input_copy_unchanged

    pure logical function is_same(a, b)
        !! The time `changed` moves even if `modified` is set back.
        type(file_info_t), intent(in) :: a, b
        is_same = a%device == b%device .and. a%id == b%id .and. a%size == b%size .and. &
            a%modified == b%modified .and. a%changed == b%changed
    end function is_same

    subroutine input_link(target, path, within, code)
        !! Creates a link that stays in the tree in which its path is `within`.
        character(len=*), intent(in) :: target, path, within
        integer, intent(out) :: code
        character(len=:), allocatable :: resolved
        type(status_t) :: status

        call resolve(within, target, resolved, code)
        if (code == STATE_OK) call create_parent(path, code)
        if (code /= STATE_OK) return
        call link_create(target, path, status)
        code = state_code(status)
    end subroutine input_link

    subroutine create_parent(path, code)
        character(len=*), intent(in) :: path
        integer, intent(out) :: code
        character(len=4096) :: parent
        type(status_t) :: status

        call fs_parent_path(path, parent)
        call folder_create(trim(parent), status, parents=.true.)
        code = state_code(status)
    end subroutine create_parent

    logical function missing_folder(root, path, known)
        !! Whether a part of the path does not exist, not even as a link. `known`
        !! is false if something other than a folder is in the way.
        character(len=*), intent(in) :: root, path
        logical, intent(out) :: known
        type(folder_t) :: place, folder
        type(status_t) :: status, closing

        missing_folder = .false.
        call folder_open(place, root, status, follow=.false.)
        known = status%ok()
        if (.not. known) return
        call open_below(place, path, .false., folder, status)
        if (status%ok()) call folder_close(folder, closing)
        call folder_close(place, closing)
        missing_folder = status%code == STD_ERR_NOT_FOUND
        known = status%ok() .or. missing_folder
    end function missing_folder

end module fo_input_tree
