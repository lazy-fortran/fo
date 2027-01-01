module fo_project
    !! What fpm.toml says about a package and those it needs.
    use fo_fetch, only: fetch_commit
    use fo_text, only: append, base_name, joined, stop_with, words
    use fo_toml, only: toml_read, toml_t, TOML_TABLE, TOML_STRING
    use fortstd_status, only: status_t
    use fortstd_string, only: replace_all, string_list_t
    use fortstd_system, only: file_exists, file_read_all, folder_exists, system_name
    implicit none
    private

    integer, parameter, public :: IS_APP = 1, IS_TEST = 2, IS_EXAMPLE = 3
    character(len=7), parameter, public :: KIND_NAMES(3) = ['app    ', 'test   ', 'example']

    type, public :: target_t
        !! A program of the package.
        integer :: kind = IS_APP
        character(len=:), allocatable :: name, main     ! file with the program
        type(string_list_t) :: link
        type(string_list_t) :: arguments
        logical :: is_slow = .false.
    end type target_t

    type, public :: dependency_t
        character(len=:), allocatable :: name, url, commit, branch, path
    end type dependency_t

    type, public :: input_group_t
        type(string_list_t) :: tests, paths
    end type input_group_t

    type, public :: package_t
        character(len=:), allocatable :: name, version, folder
        type(string_list_t) :: sources          ! folders
        type(string_list_t) :: includes         ! folders
        type(string_list_t) :: macros, flags, link
        type(string_list_t) :: suffixes         ! of files for the preprocessor
        type(dependency_t), allocatable :: needs(:)
        type(target_t), allocatable :: targets(:)
        logical :: implicit_typing = .false., is_preprocessed = .false.
        logical :: finds(3) = .true.            ! programs in app, test, example without an entry
        character(len=:), allocatable :: form   ! free, fixed or default
        ! [extra.fo] of the project itself
        type(string_list_t) :: slow, inputs
        type(input_group_t), allocatable :: groups(:)
        type(target_t), allocatable :: test_arguments(:)
        integer :: limit = 120, slow_limit = 1800       ! seconds
        logical :: raises_pins = .false.
        character(len=:), allocatable :: last_step      ! program that finishes a release build
    end type package_t

    public :: project_read

contains

    subroutine project_read(packages, features, with_tests, locals)
        !! The package in the current folder and all it needs. The first one
        !! that names a dependency decides about its version, those close to
        !! the project first.
        type(package_t), allocatable, intent(out) :: packages(:)
        type(string_list_t), intent(in) :: features
        logical, intent(in) :: with_tests
        type(string_list_t), intent(in) :: locals       ! folders that stand in for packages of their names
        type(package_t), allocatable :: grown(:)
        type(package_t) :: other
        type(string_list_t) :: names, local_names
        character(len=:), allocatable :: folder
        integer :: k, i, j
        do k = 1, locals%n
            call package_read(locals%items(k)%s, features, .false., .false., other)
            call local_names%push(other%name)
        end do
        allocate (packages(1))
        call package_read('', features, .true., with_tests, packages(1))
        call names%push(packages(1)%name)
        k = 1
        do while (k <= size(packages))
            do i = 1, size(packages(k)%needs)
                associate (need => packages(k)%needs(i))
                    if (names%has(need%name)) cycle
                    call names%push(need%name)
                    do j = 1, locals%n
                        if (local_names%items(j)%s == need%name) exit
                    end do
                    if (j <= locals%n) then
                        folder = locals%items(j)%s
                    else if (len(need%path) > 0) then
                        folder = joined(packages(k)%folder, need%path)
                        if (.not. folder_exists(folder)) call stop_with('no folder ' // folder // ' for ' // need%name)
                    else
                        call fetch_commit(need%name, need%url, need%commit, need%branch, folder)
                    end if
                end associate
                allocate (grown(size(packages) + 1))
                grown(:size(packages)) = packages
                call package_read(folder, features, .false., .false., grown(size(grown)))
                call move_alloc(grown, packages)
            end do
            k = k + 1
        end do
    end subroutine project_read

    subroutine package_read(folder, features, is_project, with_tests, p)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: features
        logical, intent(in) :: is_project, with_tests
        type(package_t), intent(out) :: p
        character(len=:), allocatable :: text, error, name
        type(toml_t) :: t
        type(status_t) :: status
        type(string_list_t) :: active
        integer :: k, node, group

        name = joined(folder, 'fpm.toml')
        call file_read_all(name, text, status)
        if (.not. status%ok()) call stop_with('no ' // name)
        call toml_read(text, t, error)
        if (len(error) > 0) call stop_with(name // ':' // error)
        p%folder = folder
        p%name = base_name(folder)
        call t%text(1, 'name', p%name)
        p%version = '0'
        call t%text(1, 'version', p%version)
        if (file_exists(joined(folder, p%version))) then        ! it is in a file
            call file_read_all(joined(folder, p%version), text, status)
            p%version = trim(text(:index(text // achar(10), achar(10)) - 1))
        end if
        p%form = 'free'
        call t%text(1, 'fortran.source-form', p%form)
        p%implicit_typing = t%flag(1, 'fortran.implicit-typing', .false.)
        text = 'src'
        call t%text(1, 'library.source-dir', text)
        if (folder_exists(joined(folder, text))) call p%sources%push(joined(folder, text))
        call t%list(1, 'library.include-dir', p%includes)
        if (p%includes%n == 0) call p%includes%push('include')
        call keep_folders(folder, p%includes)

        call t%list(1, 'build.link', p%link)
        call t%list(1, 'build.flags', p%flags)
        call settings(t, 1, p)
        allocate (p%needs(0))
        call dependencies(t, t%at(1, 'dependencies'), p)
        if (with_tests) call dependencies(t, t%at(1, 'dev-dependencies'), p)

        do k = 1, features%n
            if (t%at(t%at(1, 'features'), features%items(k)%s) > 0) call active%push(features%items(k)%s)
            if (t%at(1, 'profiles') > 0) call t%list(t%at(1, 'profiles'), features%items(k)%s, active)
        end do
        if (active%n == 0 .and. features%n == 0) call t%list(1, 'profiles.default', active)
        do k = 1, active%n
            node = t%at(1, 'features.' // active%items(k)%s)
            if (node == 0) cycle
            call settings(t, node, p)
            call dependencies(t, t%at(node, 'dependencies'), p)
            node = t%at(node, trim(system_name()))
            if (node > 0) call settings(t, node, p)
        end do

        allocate (p%targets(0), p%groups(0), p%test_arguments(0))
        if (.not. is_project) return
        p%finds(IS_APP) = t%flag(1, 'build.auto-executables', .true.)
        p%finds(IS_TEST) = t%flag(1, 'build.auto-tests', .true.)
        p%finds(IS_EXAMPLE) = t%flag(1, 'build.auto-examples', .true.)
        call targets(t, 'executable', IS_APP, 'app', p)
        call targets(t, 'test', IS_TEST, 'test', p)
        call targets(t, 'example', IS_EXAMPLE, 'example', p)

        call t%list(1, 'extra.fo.flags', p%flags)
        p%limit = t%number(1, 'extra.fo.test-timeout', p%limit)
        p%slow_limit = t%number(1, 'extra.fo.slow-test-timeout', max(p%slow_limit, p%limit))
        p%raises_pins = t%flag(1, 'extra.fo.raise-pins', .false.)
        p%last_step = ''
        call t%text(1, 'extra.fo.last-step', p%last_step)
        node = t%first(t%at(1, 'extra.fo.inputs'))
        do while (node > 0)
            text = ''
            call t%text(node, 'path', text)
            if (t%kind(node) == TOML_STRING) call t%text(node, '', text)
            if (len(text) > 0) call p%inputs%push(text)
            node = t%next(node)
        end do
        group = t%first(t%at(1, 'extra.fo.test-groups'))
        do while (group > 0)
            if (t%key(group) == 'slow') then
                call t%list(group, 'tests', p%slow)
            else
                p%groups = [p%groups, input_group_t()]
                call t%list(group, 'tests', p%groups(size(p%groups))%tests)
                call t%list(group, 'inputs', p%groups(size(p%groups))%paths)
            end if
            group = t%next(group)
        end do
        group = t%at(1, 'extra.fo.test-args')
        node = t%first(group)
        do while (node > 0)
            p%test_arguments = [p%test_arguments, target_t(kind=IS_TEST)]
            associate (one => p%test_arguments(size(p%test_arguments)))
                one%name = t%key(node)
                call t%list(group, one%name, one%arguments)
            end associate
            node = t%next(node)
        end do
    end subroutine package_read

    subroutine settings(t, node, p)
        !! What the file itself and each of its features may set.
        type(toml_t), intent(in) :: t
        integer, intent(in) :: node
        type(package_t), intent(inout) :: p
        type(string_list_t) :: folders
        character(len=:), allocatable :: flags
        integer :: cpp, k
        flags = ''
        call t%text(node, 'flags', flags)
        call words(flags, p%flags)
        if (node /= 1) then
            call t%list(node, 'link', p%link)
            call t%list(node, 'build.link', p%link)
        end if
        cpp = t%at(node, 'preprocess.cpp')
        if (cpp == 0) return
        p%is_preprocessed = .true.
        call t%list(cpp, 'macros', p%macros)
        do k = 1, p%macros%n
            p%macros%items(k)%s = replace_all(p%macros%items(k)%s, '{version}', p%version)
        end do
        call t%list(cpp, 'suffixes', p%suffixes)
        call t%list(cpp, 'directories', folders)
        call keep_folders(p%folder, folders)
        call append(p%includes, folders)
    end subroutine settings

    subroutine keep_folders(folder, list)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(inout) :: list
        type(string_list_t) :: found
        integer :: k
        do k = 1, list%n
            if (folder_exists(joined(folder, list%items(k)%s))) call found%push(joined(folder, list%items(k)%s))
        end do
        list = found
    end subroutine keep_folders

    subroutine dependencies(t, table, p)
        type(toml_t), intent(in) :: t
        integer, intent(in) :: table
        type(package_t), intent(inout) :: p
        type(dependency_t) :: d
        character(len=:), allocatable :: tag
        integer :: node
        node = t%first(table)
        do while (node > 0)
            d%name = t%key(node)
            d%url = ''
            d%commit = ''
            d%branch = ''
            d%path = ''
            tag = ''
            call t%text(node, 'git', d%url)
            call t%text(node, 'path', d%path)
            call t%text(node, 'rev', d%commit)
            call t%text(node, 'branch', d%branch)
            call t%text(node, 'tag', tag)
            if (len(tag) > 0) d%branch = 'refs/tags/' // tag
            if (t%kind(node) /= TOML_TABLE .or. len(d%url) + len(d%path) == 0) then
                select case (d%name)
                case ('openmp')
                    call p%link%push('openmp')
                case ('blas', 'lapack')
                    if (system_name() == 'macos') then
                        call p%link%push('-framework')
                        call p%link%push('Accelerate')
                    else
                        call p%link%push(d%name)
                    end if
                case default
                    call stop_with('fpm.toml: ' // d%name // ' needs "git" or "path"')
                end select
            else
                p%needs = [p%needs, d]
            end if
            node = t%next(node)
        end do
    end subroutine dependencies

    subroutine targets(t, table, kind, folder, p)
        type(toml_t), intent(in) :: t
        character(len=*), intent(in) :: table, folder
        integer, intent(in) :: kind
        type(package_t), intent(inout) :: p
        type(target_t) :: one
        character(len=:), allocatable :: from
        integer :: node
        node = t%first(t%at(1, table))
        do while (node > 0)
            one = target_t(kind=kind)
            one%name = p%name
            call t%text(node, 'name', one%name)
            from = folder
            call t%text(node, 'source-dir', from)
            one%main = 'main.f90'
            call t%text(node, 'main', one%main)
            one%main = joined(from, one%main)
            call t%list(node, 'link', one%link)
            if (.not. file_exists(one%main)) call stop_with('fpm.toml: ' // one%name // ' has no file ' // one%main)
            p%targets = [p%targets, one]
            node = t%next(node)
        end do
    end subroutine targets

end module fo_project
