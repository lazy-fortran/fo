module fo_source_files
    !! The Fortran sources of a project folder.
    use, intrinsic :: iso_fortran_env, only: error_unit, int64
    use fortstd_status, only: status_t, STD_ERR_ARGUMENT
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_exists, file_info, file_info_t, folder_list, KIND_FILE, &
        KIND_FOLDER
    implicit none
    private

    public :: is_fortran_source, source_files

    type :: search_t
        type(string_list_t) :: found
        logical :: is_project = .false.
        logical :: is_repository = .false.
        integer :: n_seen = 0
        integer(int64), allocatable :: seen(:, :)
    end type search_t

contains

    pure logical function is_fortran_source(path)
        character(len=*), intent(in) :: path
        integer :: dot

        dot = index(path, '.', back=.true.)
        is_fortran_source = .false.
        if (dot > 0) is_fortran_source = any(trim(path(dot:)) == ['.f90', '.F90', '.f  ', '.F  '])
    end function is_fortran_source

    subroutine source_files(root, files, ierr)
        !! Sorted. Folders of other projects, of builds and of packages are left
        !! out. Links are followed, each folder once.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(out) :: files
        integer, intent(out) :: ierr
        type(search_t) :: search
        type(file_info_t) :: info
        type(status_t) :: status

        allocate (search%seen(2, 64))
        search%is_project = file_exists(root//'/fpm.toml')
        call file_info(root//'/.git', info, status)       ! a folder or, in a worktree, a file
        search%is_repository = status%ok()
        call collect(search, root, 0, ierr)
        if (ierr /= 0) return
        call search%found%sort()
        files = search%found
    end subroutine source_files

    recursive subroutine collect(search, folder, depth, ierr)
        type(search_t), intent(inout) :: search
        character(len=*), intent(in) :: folder
        integer, intent(in) :: depth
        integer, intent(out) :: ierr
        type(string_list_t) :: names
        type(status_t) :: status
        type(file_info_t) :: info
        integer, allocatable :: kinds(:)
        character(len=:), allocatable :: path
        integer :: k

        ierr = 0
        call file_info(folder, info, status)
        if (status%ok()) then
            if (is_seen(search, info)) return
            call folder_list(folder, names, kinds, status)
        end if
        if (.not. status%ok()) then
            if (depth == 0) ierr = 1
            ! Sources below it exist, but no name reaches them.
            if (status%code == STD_ERR_ARGUMENT) then
                write (error_unit, '(a)') 'fo: source scan path exceeds supported length'
                ierr = 1
            end if
            return
        end if
        do k = 1, names%n
            if (is_left_out(names%items(k)%s, search%is_project, depth)) cycle
            ! As with make. Below a source folder it can hold sources.
            if (search%is_repository .and. depth == 0 .and. names%items(k)%s == 'build') cycle
            path = folder//'/'//names%items(k)%s
            if (kinds(k) /= KIND_FILE .and. kinds(k) /= KIND_FOLDER) then
                call file_info(path, info, status)
                if (.not. status%ok()) cycle
                kinds(k) = info%kind
            end if
            if (kinds(k) == KIND_FILE) then
                if (is_fortran_source(path)) call search%found%push(path)
            else if (kinds(k) == KIND_FOLDER) then
                if (file_exists(path//'/fpm.toml')) cycle
                ! A build of CMake, whatever its name. Its sources are copies.
                if (file_exists(path//'/CMakeCache.txt')) cycle
                call collect(search, path, depth + 1, ierr)
                if (ierr /= 0) return
            end if
        end do
    end subroutine collect

    logical function is_seen(search, info)
        !! Notes the folder. A link can lead back to a folder above it.
        type(search_t), intent(inout) :: search
        type(file_info_t), intent(in) :: info
        integer(int64), allocatable :: grown(:, :)
        integer :: k

        is_seen = .true.
        do k = 1, search%n_seen
            if (search%seen(1, k) == info%device .and. search%seen(2, k) == info%id) return
        end do
        is_seen = .false.
        if (search%n_seen == size(search%seen, 2)) then
            allocate (grown(2, 2*search%n_seen))
            grown(:, :search%n_seen) = search%seen
            call move_alloc(grown, search%seen)
        end if
        search%n_seen = search%n_seen + 1
        search%seen(:, search%n_seen) = [info%device, info%id]
    end function is_seen

    pure logical function is_left_out(name, is_project, depth)
        !! Hidden folders never hold sources of the project. fpm reads only the
        !! configured source folders, so below them a folder named "venv" is an
        !! ordinary one, and the other names count only directly in the project.
        !! Without fpm.toml they count at any depth.
        character(len=*), intent(in) :: name
        logical, intent(in) :: is_project
        integer, intent(in) :: depth
        character(len=*), parameter :: LEFT_OUT(*) = [character(len=13) :: 'node_modules', 'venv', &
            '__pycache__', 'site-packages', '_deps', 'dependencies', 'deps-src']

        is_left_out = index(name, '.') == 1 .or. name == 'CMakeFiles' .or. name == '_skbuild'
        if (is_left_out .or. (is_project .and. depth > 0)) return
        is_left_out = any(name == LEFT_OUT)
        if (is_project) is_left_out = is_left_out .or. index(name, 'build') == 1 .or. name == 'SRC'
    end function is_left_out

end module fo_source_files
