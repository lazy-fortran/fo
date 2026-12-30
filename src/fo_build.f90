module fo_build
    !! A build is a set of actions: compile a file, link a program. The key of
    !! an action is the hash of its command and of the contents of all it reads.
    !! It runs only if neither the folder nor the store has a result for its key.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_compiler, only: compiler_choose, compiler_identify, compiler_modules, compiler_t
    use fo_files, only: files_hash, files_scan, files_t, is_fortran, is_source, list_tree, stamp_of
    use fo_project, only: IS_APP, IS_TEST, KIND_NAMES, package_t, project_read, target_t
    use fo_store, only: product_t, store_find, store_keep, store_open, store_trim
    use fo_text, only: append, base_name, folder_of, joined, LINE, say, stem, stop_with, words
    use fortstd_hash, only: sha256_string
    use fortstd_map, only: str_map_t
    use fortstd_program, only: event_t, EVENT_CLOSED, EVENT_DATA, EVENT_ENDED, job_t, program_close, program_result, &
        program_result_t, program_start, program_t, queue_close, queue_open, queue_program, queue_read, queue_t, &
        queue_wait, STREAM_OUTPUT, STREAM_PIPE, stream_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_close, file_info, file_info_t, file_lock, file_open, file_read_all, file_remove, file_t, &
        file_write_all, folder_create, folder_list, folder_remove_tree, CREATE_IF_MISSING, OPEN_READ_WRITE, system_cores, &
        system_name, &
        link_create, link_read
    implicit none
    private

    character(len=*), parameter, public :: OUT = 'build/fo/'
    character, parameter :: TAB = achar(9)
    character(len=*), parameter :: STATE_FORM = '3'      ! new number for each change of `scan` or of the state
    integer, parameter :: WAITING = 0, READY = 1, RUNNING = 2, DONE = 3, FAILED = 4, SKIPPED = 5

    type, public :: request_t
        character(len=:), allocatable :: profile, compiler
        type(string_list_t) :: flags, features
        type(string_list_t) :: locals               ! folders in place of dependencies
        character(len=:), allocatable :: beside     ! folder whose modules a single file may use
        logical :: apps = .true., tests = .false., examples = .true.
        type(string_list_t) :: only                 ! patterns of names. All, if empty
        logical :: is_quiet = .false.
    end type request_t

    type, public :: action_t
        logical :: is_link = .false., is_archive = .false.
        integer :: file = 0, package = 0            ! what is compiled
        integer :: target = 0                       ! or linked
        integer :: n_last = 0                       ! archives at the end of the command
        character(len=:), allocatable :: output
        integer, allocatable :: needs(:), users(:)
        integer :: n_users = 0, left = 0, state = WAITING
        character(len=:), allocatable :: key
        type(product_t), allocatable :: products(:)
        character(len=:), allocatable :: message    ! of the compiler
    end type action_t

    type :: known_t
        !! What the folder has from an earlier run.
        character(len=:), allocatable :: output, key
        type(product_t), allocatable :: products(:)
        type(string_list_t) :: stamps
    end type known_t

    type, public :: run_t
        type(program_t) :: program
        integer :: item = 0
        integer(int64) :: started = 0
        character(len=:), allocatable :: text
        integer :: n = 0
        logical :: has_ended = .false., is_closed = .false.
    end type run_t

    type, public :: build_t
        type(request_t) :: request
        type(package_t), allocatable :: packages(:)
        type(compiler_t) :: compiler
        type(files_t) :: files
        integer, allocatable :: package_of(:)       ! of each source
        integer :: n_sources = 0
        integer, allocatable :: sources(:)
        type(str_map_t) :: modules                  ! name to number of the file
        type(str_map_t) :: children                 ! module to entry of `submodules`
        type(string_list_t) :: submodules           ! numbers of files between blanks
        type(target_t), allocatable :: targets(:)
        type(action_t), allocatable :: actions(:)
        integer :: n_actions = 0
        type(known_t), allocatable :: known(:)
        type(str_map_t) :: known_at
        type(file_t) :: lock
        logical :: is_locked = .false., uses_openmp = .false., has_failed = .false., is_changed = .false.
        character(len=:), allocatable :: state_path, macros, here
        integer :: n_run = 0, n_reused = 0, n_failed = 0
    end type build_t

    public :: build_includes_of
    public :: build_prepare, build_plan, build_run, build_finish, build_leave, build_link_of, build_hash_of, run_take, run_begin

contains

    subroutine build_prepare(b, request)
        !! Finds the packages, their sources and programs.
        type(build_t), intent(inout), target :: b
        type(request_t), intent(in) :: request
        character(len=:), allocatable :: text, config, old
        type(status_t) :: status
        integer :: k

        b%request = request
        call folder_create(OUT // 'obj', status, parents=.true.)
        if (.not. status%ok()) call stop_with(status%message)
        call folder_create(OUT // 'mod', status, parents=.true.)
        call folder_create(OUT // 'tmp', status, parents=.true.)
        call folder_create(OUT // 'bin', status, parents=.true.)
        call folder_create(OUT // 'lib', status, parents=.true.)
        call take_lock(b)
        call store_open()
        call project_read(b%packages, request%features, request%tests .or. request%examples, request%locals)
        call link_folders(b%packages)
        call compiler_choose(b%compiler, request%compiler, request%profile, request%flags)
        config = STATE_FORM // b%compiler%files // LINE // request%profile // LINE // request%flags%join(' ')
        do k = 1, size(b%packages)
            if (b%packages(k)%link%has('openmp')) b%uses_openmp = .true.
            config = config // LINE // b%packages(k)%folder // ' ' // b%packages(k)%macros%join(' ')
        end do

        ! the state of the last run with the same settings
        old = sha256_string(config)
        b%state_path = OUT // 'state-' // old(:12)
        call file_read_all(b%state_path, text, status)
        if (.not. status%ok()) text = ''
        call read_state(b, text)
        if (.not. allocated(b%compiler%identity)) call compiler_identify(b%compiler)

        call find_sources(b)
        call find_targets(b)
        allocate (b%actions(256))
        call remove_strangers(b)
    end subroutine build_prepare

    subroutine build_plan(b)
        !! Chooses the actions for the programs that `b%request` names.
        type(build_t), intent(inout) :: b
        integer :: first, i, k
        first = 0
        do k = 1, size(b%targets)
            if (.not. is_wanted(b, b%targets(k))) cycle
            call plan_target(b, k)
            first = first + 1
        end do
        if (first == 0 .and. b%request%only%n == 0 .and. b%request%apps) then
            ! a library alone: all its files
            do i = 1, b%n_sources
                if (b%package_of(i) == 1 .and. in_library(b, i)) call plan_file(b, i, k)
            end do
        end if
    end subroutine build_plan

    subroutine link_folders(packages)
        !! `build/fo/dependencies/NAME` for scripts and tests that read files of
        !! a dependency, which is in a folder that all projects share.
        type(package_t), intent(in) :: packages(:)
        type(status_t) :: status
        character(len=:), allocatable :: name, target
        integer :: k
        call folder_create(OUT // 'dependencies', status, parents=.true.)
        do k = 2, size(packages)
            if (packages(k)%folder(1:1) /= '/') cycle
            name = OUT // 'dependencies/' // packages(k)%name
            call link_read(name, target, status)
            if (status%ok() .and. target == packages(k)%folder) cycle
            call file_remove(name, status)
            call link_create(packages(k)%folder, name, status)
            if (.not. status%ok()) call stop_with(status%message)
        end do
    end subroutine link_folders

    subroutine take_lock(b)
        type(build_t), intent(inout) :: b
        type(status_t) :: status
        character(len=12) :: inside
        call get_environment_variable('FO_INSIDE', inside)
        call file_open(b%lock, OUT // 'lock', OPEN_READ_WRITE, status, creation=CREATE_IF_MISSING)
        if (.not. status%ok()) call stop_with(status%message)
        call file_lock(b%lock, status)
        if (.not. status%ok()) then
            if (inside == '1') return               ! a test of this project started us
            call say('fo: another fo works here, waiting')
            call file_lock(b%lock, status, wait=.true.)
        end if
        b%is_locked = .true.
    end subroutine take_lock

    logical function in_library(b, i)
        type(build_t), intent(in) :: b
        integer, intent(in) :: i
        integer :: k
        in_library = .false.
        associate (p => b%packages(b%package_of(i)))
            do k = 1, p%sources%n
                if (index(b%files%at(b%sources(i))%path, p%sources%items(k)%s // '/') == 1) in_library = .true.
            end do
        end associate
    end function in_library

    logical function is_wanted(b, t)
        type(build_t), intent(in) :: b
        type(target_t), intent(in) :: t
        integer :: k
        select case (t%kind)
        case (IS_APP)
            is_wanted = b%request%apps
        case (IS_TEST)
            is_wanted = b%request%tests
        case default
            is_wanted = b%request%examples
        end select
        if (.not. is_wanted .or. b%request%only%n == 0) return
        if (b%request%tests .and. t%kind == IS_APP) return     ! tests may start them
        do k = 1, b%request%only%n
            if (b%request%only%items(k)%s == t%name) return
        end do
        is_wanted = .false.
    end function is_wanted

    subroutine find_sources(b)
        type(build_t), intent(inout) :: b
        type(string_list_t) :: paths
        integer, allocatable :: which(:)
        integer :: p, i, k, first
        character(len=:), allocatable :: macros, name

        allocate (b%sources(256), b%package_of(256))
        do p = 1, size(b%packages)
            paths = string_list_t()
            do i = 1, b%packages(p)%sources%n
                call list_tree(b%packages(p)%sources%items(i)%s, paths)
            end do
            if (p == 1) then
                call list_tree('app', paths)
                if (b%request%tests) call list_tree('test', paths)
                if (b%request%examples) call list_tree('example', paths)
                if (allocated(b%request%beside)) call list_folder(b%request%beside, paths)
                do i = 1, size(b%packages(1)%targets)
                    call paths%push(b%packages(1)%targets(i)%main)
                end do
            end if
            call paths%sort()
            first = b%n_sources + 1
            do i = 1, paths%n
                if (.not. is_source(paths%items(i)%s)) cycle
                if (i > 1) then
                    if (paths%items(i)%s == paths%items(i - 1)%s) cycle
                end if
                if (b%n_sources == size(b%sources)) then
                    b%sources = [b%sources, b%sources]
                    b%package_of = [b%package_of, b%package_of]
                end if
                b%n_sources = b%n_sources + 1
                call b%files%look(paths%items(i)%s, k)
                b%sources(b%n_sources) = k
                b%package_of(b%n_sources) = p
            end do
            macros = ' __GFORTRAN__ '
            do i = 1, b%packages(p)%macros%n
                name = b%packages(p)%macros%items(i)%s
                macros = macros // name(:index(name // '=', '=') - 1) // ' '
            end do
            which = b%sources(first:b%n_sources)
            call files_scan(b%files, which, macros)
            do i = first, b%n_sources
                associate (f => b%files%at(b%sources(i)))
                    if (is_fortran(f%path) .and. .not. f%is_program) call register(b, i, f%provides, f%parent)
                end associate
            end do
        end do
    end subroutine find_sources

    subroutine list_folder(folder, paths)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(inout) :: paths
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k
        call folder_list(folder, names, kinds, status)
        do k = 1, names%n
            if (is_fortran(names%items(k)%s)) call paths%push(joined(folder, names%items(k)%s))
        end do
    end subroutine list_folder

    subroutine register(b, i, provides, parent)
        type(build_t), intent(inout) :: b
        integer, intent(in) :: i
        character(len=*), intent(in) :: provides, parent
        type(string_list_t) :: names
        character(len=12) :: number
        integer(int64) :: v
        integer :: k
        call words(provides, names)
        do k = 1, names%n
            if (.not. b%modules%has(names%items(k)%s)) call b%modules%set(names%items(k)%s, int(i, int64))
        end do
        if (len(parent) == 0) return
        write (number, '(i0)') i
        if (b%children%get(parent, v)) then
            b%submodules%items(v)%s = b%submodules%items(v)%s // ' ' // trim(number)
        else
            call b%submodules%push(trim(number))
            call b%children%set(parent, int(b%submodules%n, int64))
        end if
    end subroutine register

    subroutine find_targets(b)
        !! The programs of fpm.toml, and those found in app, test and example.
        type(build_t), intent(inout) :: b
        type(target_t) :: one
        character(len=:), allocatable :: path
        integer :: i, k, kind
        b%targets = b%packages(1)%targets
        do i = 1, b%n_sources
            if (b%package_of(i) /= 1) cycle
            if (.not. b%files%at(b%sources(i))%is_program) cycle
            path = b%files%at(b%sources(i))%path
            do kind = 1, 3
                if (index(path, trim(KIND_NAMES(kind)) // '/') == 1) exit
            end do
            if (kind > 3) cycle
            if (.not. b%packages(1)%finds(kind)) cycle
            do k = 1, size(b%targets)
                if (b%targets(k)%main == path) exit
            end do
            if (k <= size(b%targets)) cycle
            one = target_t(kind=kind)
            one%main = path
            one%name = stem(path)
            if (kind == IS_APP .and. path == 'app/main.f90') one%name = b%packages(1)%name
            b%targets = [b%targets, one]
        end do
        associate (given => b%packages(1)%test_arguments)
            do i = 1, size(given)
                do k = 1, size(b%targets)
                    if (b%targets(k)%kind /= IS_TEST .or. b%targets(k)%name /= given(i)%name) cycle
                    b%targets(k)%arguments = given(i)%arguments
                end do
            end do
        end associate
    end subroutine find_targets

    ! the plan

    subroutine plan_target(b, t)
        !! The main file, the modules it uses, and for all files without a module
        !! an archive for each package, from which the linker takes what is called.
        type(build_t), intent(inout) :: b
        integer, intent(in) :: t
        logical, allocatable :: is_in(:), is_used(:)
        integer, allocatable :: stack(:), needs(:), loose(:)
        integer :: i, k, n, a, main, top, p, n_loose, pass
        character(len=:), allocatable :: folder

        allocate (is_in(b%n_sources), source=.false.)
        allocate (is_used(size(b%packages)), source=.false.)
        allocate (stack(b%n_sources), needs(b%n_sources), loose(b%n_sources))
        main = 0
        do i = 1, b%n_sources
            if (b%files%at(b%sources(i))%path == b%targets(t)%main) main = i
        end do
        if (main == 0) call stop_with('no file ' // b%targets(t)%main)
        call visit(main)
        do i = 1, b%n_sources
            if (is_in(i)) is_used(b%package_of(i)) = .true.
        end do
        is_used(1) = .true.
        folder = folder_of(b%targets(t)%main)
        do i = 1, b%n_sources
            if (.not. is_loose(b%files%at(b%sources(i)))) cycle
            if (is_wanted_loose(i)) call visit_uses(i)
        end do
        n = 0
        do i = 1, b%n_sources
            if (.not. is_in(i)) cycle
            if (i /= main .and. is_loose(b%files%at(b%sources(i)))) cycle
            call plan_file(b, i, a)
            n = n + 1
            needs(n) = a
        end do
        ! archives of packages that are used come first, those that perhaps only
        ! a C name leads to last
        do pass = 1, 2
            do p = 1, size(b%packages)
                if (is_used(p) .neqv. pass == 1) cycle
                n_loose = 0
                do i = 1, b%n_sources
                    if (b%package_of(i) /= p .or. i == main) cycle
                    if (.not. is_loose(b%files%at(b%sources(i)))) cycle
                    if (.not. is_wanted_loose(i)) cycle
                    call plan_file(b, i, a)
                    n_loose = n_loose + 1
                    loose(n_loose) = a
                end do
                if (n_loose == 0) cycle
                call plan_archive(b, p, folder, loose(:n_loose), a)
                n = n + 1
                needs(n) = a
                if (pass == 2) needs(n) = -a
            end do
        end do
        call add_action(b, OUT // 'bin/' // program_name(b, t), abs(needs(:n)), a)
        b%actions(a)%is_link = .true.
        b%actions(a)%target = t
        b%actions(a)%n_last = count(needs(:n) < 0)

    contains

        logical function is_wanted_loose(i)
            integer, intent(in) :: i
            is_wanted_loose = in_library(b, i)
            if (.not. is_wanted_loose .and. b%package_of(i) == 1) &
                is_wanted_loose = index(b%files%at(b%sources(i))%path, folder) == 1
        end function is_wanted_loose

        subroutine visit_uses(i)
            integer, intent(in) :: i
            type(string_list_t) :: names
            integer(int64) :: v
            integer :: m
            call words(b%files%at(b%sources(i))%uses, names)
            do m = 1, names%n
                if (b%modules%get(names%items(m)%s, v)) call visit(int(v))
            end do
        end subroutine visit_uses

        subroutine visit(start)
            integer, intent(in) :: start
            integer :: here
            type(string_list_t) :: names
            integer(int64) :: v
            if (is_in(start)) return
            top = 1
            stack(1) = start
            is_in(start) = .true.
            do while (top > 0)
                here = stack(top)
                top = top - 1
                names = string_list_t()
                call words(b%files%at(b%sources(here))%uses, names)
                do k = 1, names%n
                    if (b%modules%get(names%items(k)%s, v)) call enter(int(v))
                end do
                ! the code of a module is also in its submodules
                names = string_list_t()
                call words(b%files%at(b%sources(here))%provides, names)
                do k = 1, names%n
                    if (b%children%get(names%items(k)%s, v)) call enter_all(b%submodules%items(v)%s)
                end do
            end do
        end subroutine visit

        subroutine enter(one)
            integer, intent(in) :: one
            if (is_in(one)) return
            is_in(one) = .true.
            top = top + 1
            stack(top) = one
        end subroutine enter

        subroutine enter_all(text)
            character(len=*), intent(in) :: text
            type(string_list_t) :: numbers
            integer :: m, number
            call words(text, numbers)
            do m = 1, numbers%n
                read (numbers%items(m)%s, *) number
                call enter(number)
            end do
        end subroutine enter_all

    end subroutine plan_target

    pure logical function is_loose(f)
        !! Whether no `use` can name the file.
        use fo_files, only: source_t
        type(source_t), intent(in) :: f
        character(len=:), allocatable :: rest
        integer :: at
        is_loose = .false.
        if (f%is_program .or. .not. f%is_scanned) return
        rest = f%provides
        do
            rest = adjustl(rest)
            if (len_trim(rest) == 0) exit
            if (rest(1:1) /= '#') return
            at = index(rest, ' ')
            rest = rest(at:)
        end do
        is_loose = .true.
    end function is_loose

    subroutine plan_archive(b, p, folder, objects, a)
        type(build_t), intent(inout) :: b
        integer, intent(in) :: p, objects(:)
        character(len=*), intent(in) :: folder
        integer, intent(out) :: a
        character(len=:), allocatable :: name
        integer(int64) :: v
        integer :: k
        name = b%packages(p)%name
        if (p == 1) name = name // '-' // folder
        do k = 1, len(name)
            if (name(k:k) == '/') name(k:k) = '_'
        end do
        name = OUT // 'lib/' // name // '.a'
        if (b%known_at%get('#' // name, v)) then
            a = int(v)
            return
        end if
        call add_action(b, name, objects, a)
        b%actions(a)%is_archive = .true.
        call b%known_at%set('#' // name, int(a, int64))
    end subroutine plan_archive

    function program_name(b, t) result(name)
        !! Its own, or with the kind before it if an earlier program has the name.
        type(build_t), intent(in) :: b
        integer, intent(in) :: t
        character(len=:), allocatable :: name
        integer :: k
        name = b%targets(t)%name
        do k = 1, size(b%targets)
            if (k == t .or. b%targets(k)%name /= name) cycle
            if (k < t) name = trim(KIND_NAMES(b%targets(t)%kind)) // '-' // name
            exit
        end do
    end function program_name

    recursive subroutine plan_file(b, i, a)
        !! The action that compiles source `i`, made once.
        type(build_t), intent(inout) :: b
        integer, intent(in) :: i
        integer, intent(out) :: a
        type(string_list_t) :: names
        character(len=:), allocatable :: name, path
        integer, allocatable :: needs(:)
        integer(int64) :: v
        integer :: k, one
        path = b%files%at(b%sources(i))%path
        associate (p => b%packages(b%package_of(i)))
            name = path
            if (b%package_of(i) > 1) name = p%name // '/' // path(len(p%folder) + 2:)
        end associate
        do k = 1, len(name)
            if (name(k:k) == '/') name(k:k) = '_'
        end do
        name = OUT // 'obj/' // name // '.o'
        if (b%known_at%get('#' // name, v)) then
            a = int(v)
            if (a == 0) call stop_with('modules use each other in a circle: ' // path)
            return
        end if
        call b%known_at%set('#' // name, 0_int64)
        call words(b%files%at(b%sources(i))%uses, names)
        allocate (needs(0))
        do k = 1, names%n
            if (names%items(k)%s(1:1) == '#') cycle         ! only the linker needs it
            if (.not. b%modules%get(names%items(k)%s, v)) cycle
            if (v == i) cycle
            call plan_file(b, int(v), one)
            if (.not. any(needs == one)) needs = [needs, one]
        end do
        call add_action(b, name, needs, a)
        b%actions(a)%file = b%sources(i)
        b%actions(a)%package = b%package_of(i)
        call b%known_at%set('#' // name, int(a, int64))
    end subroutine plan_file

    subroutine add_action(b, output, needs, a)
        type(build_t), intent(inout) :: b
        character(len=*), intent(in) :: output
        integer, intent(in) :: needs(:)
        integer, intent(out) :: a
        type(action_t), allocatable :: grown(:)
        integer, allocatable :: users(:)
        integer :: k
        if (b%n_actions == size(b%actions)) then
            allocate (grown(2*b%n_actions))
            grown(:b%n_actions) = b%actions
            call move_alloc(grown, b%actions)
        end if
        b%n_actions = b%n_actions + 1
        a = b%n_actions
        b%actions(a)%output = output
        b%actions(a)%needs = needs
        b%actions(a)%left = size(needs)
        b%actions(a)%message = ''
        allocate (b%actions(a)%users(4), b%actions(a)%products(0))
        do k = 1, size(needs)
            associate (one => b%actions(needs(k)))
                if (one%n_users == size(one%users)) then
                    allocate (users(2*one%n_users))
                    users(:one%n_users) = one%users
                    call move_alloc(users, one%users)
                end if
                one%n_users = one%n_users + 1
                one%users(one%n_users) = a
            end associate
        end do
    end subroutine add_action

    subroutine remove_strangers(b)
        !! A module file whose source is gone would let its users compile.
        type(build_t), intent(inout) :: b
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        character(len=:), allocatable :: name
        integer :: k
        call folder_list(OUT // 'mod', names, kinds, status)
        do k = 1, names%n
            name = names%items(k)%s(:index(names%items(k)%s, '.', back=.true.) - 1)
            if (.not. b%modules%has(name)) call file_remove(OUT // 'mod/' // names%items(k)%s, status)
        end do
    end subroutine remove_strangers

    ! the run

    subroutine build_run(b)
        type(build_t), intent(inout), target :: b
        type(run_t), allocatable :: runs(:)
        type(queue_t) :: queue
        type(status_t) :: status
        integer, allocatable :: order(:)
        integer :: first, n, k, slot, n_running, cores, a
        logical :: is_open, is_failed
        type(program_result_t) :: result

        call hash_all(b)
        cores = system_cores()
        allocate (runs(cores), order(b%n_actions))
        n = 0
        first = 1
        do k = 1, b%n_actions
            if (b%actions(k)%left == 0) call enqueue(k)
        end do
        is_open = .false.
        n_running = 0
        do
            do while (first <= n .and. n_running < cores)
                a = order(first)
                first = first + 1
                if (is_present(b, a)) then
                    call finished(a)
                    cycle
                end if
                b%is_changed = .true.
                if (.not. is_open) then
                    call queue_open(queue, status)
                    if (.not. status%ok()) call stop_with(status%message)
                    is_open = .true.
                end if
                do slot = 1, cores
                    if (runs(slot)%item == 0) exit
                end do
                call start_action(b, a, runs(slot), slot, queue)
                n_running = n_running + 1
            end do
            if (n_running == 0) exit
            call run_take(runs, queue, slot, result)
            a = runs(slot)%item
            runs(slot)%item = 0
            n_running = n_running - 1
            call end_action(b, a, runs(slot)%text(:runs(slot)%n), result, is_failed)
            if (is_failed) then
                b%has_failed = .true.
                b%n_failed = b%n_failed + 1
                call skip_users(a)
            else
                call finished(a)
            end if
        end do
        if (is_open) call queue_close(queue, status)

    contains

        subroutine enqueue(k)
            integer, intent(in) :: k
            b%actions(k)%state = READY
            n = n + 1
            order(n) = k
        end subroutine enqueue

        subroutine finished(k)
            integer, intent(in) :: k
            integer :: i, u
            b%actions(k)%state = DONE
            do i = 1, b%actions(k)%n_users
                u = b%actions(k)%users(i)
                b%actions(u)%left = b%actions(u)%left - 1
                if (b%actions(u)%left == 0 .and. b%actions(u)%state == WAITING) call enqueue(u)
            end do
        end subroutine finished

        recursive subroutine skip_users(k)
            integer, intent(in) :: k
            integer :: i
            do i = 1, b%actions(k)%n_users
                if (b%actions(b%actions(k)%users(i))%state == SKIPPED) cycle
                b%actions(b%actions(k)%users(i))%state = SKIPPED
                call skip_users(b%actions(k)%users(i))
            end do
        end subroutine skip_users

    end subroutine build_run

    subroutine hash_all(b)
        !! Included files are found and hashed too.
        type(build_t), intent(inout) :: b
        integer, allocatable :: which(:)
        type(string_list_t) :: found
        integer :: a, k, i, first
        do a = 1, b%n_actions
            if (b%actions(a)%file == 0) cycle
            call build_includes_of(b, b%actions(a)%file, b%actions(a)%package, found)
        end do
        allocate (which(b%files%n))
        k = 0
        first = 0
        do i = 1, b%files%n
            if (.not. b%files%at(i)%is_seen) cycle
            k = k + 1
            which(k) = i
        end do
        call files_hash(b%files, which(:k))
    end subroutine hash_all

    recursive subroutine build_includes_of(b, file, package, found)
        !! Paths of all files that `file` includes, also through others.
        type(build_t), intent(inout) :: b
        integer, intent(in) :: file, package
        type(string_list_t), intent(inout) :: found
        character(len=:), allocatable :: names, name, path
        integer :: bar, k, i
        names = b%files%at(file)%includes
        do while (len(names) > 0)
            bar = index(names, '|')
            name = names(:bar - 1)
            names = names(bar + 1:)
            do i = 0, b%packages(package)%includes%n + b%packages(package)%sources%n
                if (i == 0) then
                    path = joined(folder_of(b%files%at(file)%path), name)
                else if (i <= b%packages(package)%includes%n) then
                    path = joined(b%packages(package)%includes%items(i)%s, name)
                else
                    path = joined(b%packages(package)%sources%items(i - b%packages(package)%includes%n)%s, name)
                end if
                call b%files%look(path, k)
                if (b%files%at(k)%is_there) exit
            end do
            if (.not. b%files%at(k)%is_there) cycle
            if (found%has(path)) cycle
            call found%push(path)
            if (.not. b%files%at(k)%is_scanned) call files_scan(b%files, [k], ' ')
            call build_includes_of(b, k, package, found)
        end do
    end subroutine build_includes_of

    logical function is_present(b, a)
        !! Whether the result is in the folder or could be taken from the store.
        type(build_t), intent(inout) :: b
        integer, intent(in) :: a
        integer(int64) :: v
        integer :: k
        type(product_t), allocatable :: products(:)
        character(len=:), allocatable :: note
        call make_key(b, a)
        is_present = .false.
        if (b%known_at%get(b%actions(a)%output, v)) then
            associate (old => b%known(v))
                if (old%key == b%actions(a)%key) then
                    is_present = .true.
                    do k = 1, size(old%products)
                        if (short_stamp(old%products(k)%path) /= old%stamps%items(k)%s) is_present = .false.
                    end do
                    if (is_present) then
                        b%actions(a)%products = old%products
                        return
                    end if
                end if
            end associate
        end if
        b%is_changed = .true.
        call store_find(b%actions(a)%key, products, note, is_present)
        if (.not. is_present) return
        b%n_reused = b%n_reused + 1
        b%actions(a)%products = products
    end function is_present

    function short_stamp(path) result(stamp)
        !! Size and number of a file that nobody writes to.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: stamp
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=48) :: text
        call file_info(path, info, status)
        stamp = ''
        if (.not. status%ok()) return
        write (text, '(i0,":",i0)') info%size, info%id
        stamp = trim(text)
    end function short_stamp

    subroutine make_key(b, a)
        type(build_t), intent(inout) :: b
        integer, intent(in) :: a
        type(string_list_t) :: command, found
        character(len=:), allocatable :: text, stamp
        integer :: k, i, n
        character(len=64) :: hex
        call command_of(b, a, command, for_key=.true.)
        text = 'fo 3' // LINE // b%compiler%identity // LINE // command%join(LINE) // LINE
        if (b%actions(a)%file == 0) then
            do i = 1, size(b%actions(a)%needs)
                associate (one => b%actions(b%actions(a)%needs(i)))
                    do k = 1, size(one%products)
                        if (one%products(k)%path == one%output) text = text // one%products(k)%hash // LINE
                    end do
                end associate
            end do
            do i = 1, command%n
                ! a library that is given by its path
                n = len(command%items(i)%s)
                if (command%items(i)%s(:1) == '-' .or. n < 3 .or. index(command%items(i)%s, OUT) == 1) cycle
                if (command%items(i)%s(n - 1:) /= '.a' .and. command%items(i)%s(n - 1:) /= 'so') cycle
                call stamp_of(command%items(i)%s, stamp, 0_int64)
                text = text // stamp // LINE
            end do
        else
            text = text // b%files%at(b%actions(a)%file)%hash // LINE
            call build_includes_of(b, b%actions(a)%file, b%actions(a)%package, found)
            do i = 1, found%n
                call b%files%look(found%items(i)%s, k)
                text = text // found%items(i)%s // ' ' // b%files%at(k)%hash // LINE
            end do
            do i = 1, size(b%actions(a)%needs)
                associate (one => b%actions(b%actions(a)%needs(i)))
                    do k = 1, size(one%products)
                        if (one%products(k)%path == one%output) cycle
                        n = len(one%products(k)%path)
                        ! only submodules read the private parts of a module
                        if (one%products(k)%path(max(1, n - 4):) == '.smod' .and. &
                            len(b%files%at(b%actions(a)%file)%parent) == 0) cycle
                        text = text // one%products(k)%path // ' ' // one%products(k)%hash // LINE
                    end do
                end associate
            end do
        end if
        hex = sha256_string(text)
        b%actions(a)%key = hex
    end subroutine make_key

    function work_folder(b, a) result(folder)
        type(build_t), intent(in) :: b
        integer, intent(in) :: a
        character(len=:), allocatable :: folder
        folder = OUT // 'tmp/' // base_name(b%actions(a)%output)
    end function work_folder

    subroutine command_of(b, a, c, for_key)
        !! The first item is the program.
        type(build_t), intent(in) :: b
        integer, intent(in) :: a
        type(string_list_t), intent(out) :: c
        logical, intent(in) :: for_key
        character(len=:), allocatable :: path, ending, work
        logical :: is_fortran_
        integer :: k, i, n

        work = work_folder(b, a)
        if (b%actions(a)%is_archive) then
            call c%push('ar')
            call c%push('rcs')
            call c%push(work // '/' // base_name(b%actions(a)%output))
            do i = 1, size(b%actions(a)%needs)
                call c%push(b%actions(b%actions(a)%needs(i))%output)
            end do
            return
        end if
        if (b%actions(a)%is_link) then
            call c%push(b%compiler%command)
            call c%push('-o')
            call c%push(work // '/' // base_name(b%actions(a)%output))
            call append(c, b%compiler%profile)
            call append(c, b%compiler%link)
            call append(c, b%packages(1)%flags)
            n = size(b%actions(a)%needs) - b%actions(a)%n_last
            do i = 1, n
                call c%push(b%actions(b%actions(a)%needs(i))%output)
            end do
            call libraries()
            if (b%actions(a)%n_last > 0) then
                call c%push('-lc')
                do i = n + 1, n + b%actions(a)%n_last
                    call c%push(b%actions(b%actions(a)%needs(i))%output)
                end do
                call libraries()
            end if
            if (b%uses_openmp) call c%push('-fopenmp')
            return
        end if

        path = b%files%at(b%actions(a)%file)%path
        ending = path(index(path, '.', back=.true.) + 1:)
        is_fortran_ = is_fortran(path)
        associate (p => b%packages(b%actions(a)%package))
            if (is_fortran_) then
                call c%push(b%compiler%command)
                call append(c, b%compiler%base)
                if (index(b%compiler%command, 'gfortran') > 0) then
                    if (.not. p%implicit_typing) call c%push('-fimplicit-none')
                    if (p%form == 'free') call c%push('-ffree-form')
                    if (p%form == 'fixed') call c%push('-ffixed-form')
                    if (p%is_preprocessed .and. (p%suffixes%n == 0 .or. p%suffixes%has(ending) .or. &
                        p%suffixes%has('.' // ending))) call c%push('-cpp')
                end if
                call append(c, p%flags)
                call append(c, b%compiler%profile)
                call compiler_modules(b%compiler, work, OUT // 'mod', c)
            else
                if (ending == 'c' .or. ending == 'm') then
                    call c%push(b%compiler%c)
                else
                    call c%push(b%compiler%cpp)
                end if
                call words('-O2 -ffunction-sections -fdata-sections', c)
                if (b%compiler%is_debug) call c%push('-g')
            end if
            if (b%uses_openmp .and. (is_fortran_ .or. system_name() /= 'macos')) call c%push('-fopenmp')
            do k = 1, p%macros%n
                call c%push('-D' // p%macros%items(k)%s)
            end do
            do k = 1, p%includes%n
                call c%push('-I' // p%includes%items(k)%s)
            end do
            if (is_fortran_) then
                do k = 1, p%sources%n
                    call c%push('-I' // p%sources%items(k)%s)
                end do
            end if
        end associate
        if (b%compiler%is_debug .and. .not. for_key) call c%push('-fdebug-prefix-map=' // b%here // '=.')
        call c%push('-c')
        call c%push(path)
        call c%push('-o')
        call c%push(work // '/' // base_name(b%actions(a)%output))

    contains

        subroutine libraries()
            integer :: m, l
            do m = 1, size(b%packages)
                do l = 1, b%packages(m)%link%n
                    call library(b%packages(m)%link%items(l)%s)
                end do
            end do
            do l = 1, b%targets(b%actions(a)%target)%link%n
                call library(b%targets(b%actions(a)%target)%link%items(l)%s)
            end do
        end subroutine libraries

        subroutine library(name)
            character(len=*), intent(in) :: name
            if (name == 'openmp') return
            if (name(1:1) == '-' .or. index(name, '/') > 0 .or. name == 'Accelerate') then
                call c%push(name)
            else
                call c%push('-l' // name)
            end if
        end subroutine library

    end subroutine command_of

    subroutine start_action(b, a, run, slot, queue)
        type(build_t), intent(inout) :: b
        integer, intent(in) :: a, slot
        type(run_t), intent(inout) :: run
        type(queue_t), intent(inout) :: queue
        type(string_list_t) :: command
        type(job_t) :: job
        type(status_t) :: status
        integer :: k
        call folder_create(work_folder(b, a), status, parents=.true.)
        if (.not. allocated(b%here)) then
            b%here = ''
            if (b%compiler%is_debug) call own_folder(b%here)
        end if
        call command_of(b, a, command, for_key=.false.)
        job%program = command%items(1)%s
        do k = 2, command%n
            call job%arguments%push(command%items(k)%s)
        end do
        b%n_run = b%n_run + 1
        call run_begin(run, job, a, slot, queue)
        b%actions(a)%state = RUNNING
    end subroutine start_action

    subroutine own_folder(folder)
        use fortstd_system, only: name_resolve
        character(len=:), allocatable, intent(inout) :: folder
        type(status_t) :: status
        call name_resolve('.', folder, status)
    end subroutine own_folder

    subroutine run_begin(run, job, item, slot, queue)
        !! Starts a program whose output and errors are collected.
        type(run_t), intent(inout) :: run
        type(job_t), intent(inout) :: job
        integer, intent(in) :: item, slot
        type(queue_t), intent(inout) :: queue
        type(status_t) :: status
        job%output = stream_t(STREAM_PIPE)
        job%error = stream_t(STREAM_OUTPUT)
        run%item = item
        run%n = 0
        run%has_ended = .false.
        run%is_closed = .false.
        if (.not. allocated(run%text)) allocate (character(len=4096) :: run%text)
        call program_start(run%program, job, status)
        if (status%ok()) call queue_read(queue, run%program%output, 2*slot - 1, status)
        if (status%ok()) call queue_program(queue, run%program, 2*slot, status)
        if (.not. status%ok()) call stop_with(status%message)
        run%started = run%program%started
    end subroutine run_begin

    subroutine run_take(runs, queue, slot, result, limit)
        !! Waits until a program has ended and all it wrote has arrived. After
        !! `limit` nanoseconds `slot` is 0.
        type(run_t), intent(inout) :: runs(:)
        type(queue_t), intent(inout) :: queue
        integer, intent(out) :: slot
        type(program_result_t), intent(out) :: result
        integer(int64), intent(in), optional :: limit
        type(event_t) :: event
        type(status_t) :: status
        character(len=:), allocatable :: grown
        do
            if (present(limit)) then
                call queue_wait(queue, event, status, limit)
            else
                call queue_wait(queue, event, status)
            end if
            if (.not. status%ok()) call stop_with(status%message)
            slot = (event%tag + 1)/2
            if (slot == 0) return
            associate (run => runs(slot))
                select case (event%kind)
                case (EVENT_DATA)
                    do while (run%n + len(event%text) > len(run%text))
                        allocate (character(len=2*len(run%text)) :: grown)
                        grown(:run%n) = run%text(:run%n)
                        call move_alloc(grown, run%text)
                    end do
                    run%text(run%n + 1:run%n + len(event%text)) = event%text
                    run%n = run%n + len(event%text)
                case (EVENT_CLOSED)
                    run%is_closed = .true.
                case (EVENT_ENDED)
                    run%has_ended = .true.
                    call program_result(run%program, result, status)
                    run%program%result = result
                end select
                if (run%has_ended .and. run%is_closed) then
                    result = run%program%result
                    call program_close(run%program, status)
                    return
                end if
            end associate
        end do
    end subroutine run_take

    subroutine end_action(b, a, text, result, is_failed)
        type(build_t), intent(inout) :: b
        integer, intent(in) :: a
        character(len=*), intent(in) :: text
        type(program_result_t), intent(in) :: result
        logical, intent(out) :: is_failed
        type(string_list_t) :: names, made
        type(product_t), allocatable :: products(:)
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        character(len=:), allocatable :: work, own
        integer :: k
        work = work_folder(b, a)
        own = base_name(b%actions(a)%output)
        is_failed = result%exit_code /= 0
        b%actions(a)%message = text
        if (len_trim(text) > 0 .and. (is_failed .or. .not. (b%request%is_quiet .or. b%actions(a)%is_link))) call show(text)
        if (is_failed) then
            b%actions(a)%state = FAILED
            if (len_trim(text) == 0) call say('fo: the compiler stopped at ' // b%actions(a)%output)
            call folder_remove_tree(work, status)
            return
        end if
        ! all files that the compiler left are results
        call folder_list(work, names, kinds, status)
        call names%sort()
        allocate (products(names%n))
        do k = 1, names%n
            call made%push(work // '/' // names%items(k)%s)
            if (names%items(k)%s == own) then
                products(k)%path = b%actions(a)%output
            else
                products(k)%path = OUT // 'mod/' // names%items(k)%s
            end if
        end do
        call store_keep(b%actions(a)%key, made, products, text)
        b%actions(a)%products = products
        call folder_remove_tree(work, status)
    end subroutine end_action

    subroutine show(text)
        !! What a compiler said, without the empty lines of gfortran.
        character(len=*), intent(in) :: text
        integer :: first, last
        first = 1
        do while (first <= len(text))
            last = first + index(text(first:) // LINE, LINE) - 2
            if (len_trim(text(first:last)) > 0) call say(trim(text(first:last)))
            first = last + 2
        end do
    end subroutine show

    integer function build_link_of(b, t) result(a)
        !! The action that links target `t`, or 0.
        type(build_t), intent(in) :: b
        integer, intent(in) :: t
        do a = b%n_actions, 1, -1
            if (b%actions(a)%is_link .and. b%actions(a)%target == t) return
        end do
        a = 0
    end function build_link_of

    ! the state between runs

    subroutine read_state(b, text)
        !! Identity of the compiler, lines of tests, known results, files.
        type(build_t), intent(inout) :: b
        character(len=*), intent(in) :: text
        integer :: first, last, k, n
        type(string_list_t) :: parts
        type(file_info_t) :: info
        type(status_t) :: status
        allocate (b%known(0))
        if (len(text) == 0) return
        call file_info(b%state_path, info, status)
        b%files%saved = info%modified
        first = 1
        n = 0
        deallocate (b%known)
        allocate (b%known(count_lines(text, 'A')))
        do while (first <= len(text))
            last = first + index(text(first:), LINE) - 2
            select case (text(first:first))
            case ('C')
                b%compiler%identity = text(first + 1:last)
            case ('A')
                call cut(text(first + 1:last), parts)
                n = n + 1
                b%known(n)%output = parts%items(1)%s
                b%known(n)%key = parts%items(2)%s
                allocate (b%known(n)%products((parts%n - 2)/3))
                do k = 1, size(b%known(n)%products)
                    b%known(n)%products(k)%path = parts%items(3*k)%s
                    b%known(n)%products(k)%hash = parts%items(3*k + 1)%s
                    call b%known(n)%stamps%push(parts%items(3*k + 2)%s)
                end do
                call b%known_at%set(parts%items(1)%s, int(n, int64))
            case default
                exit
            end select
            first = last + 2
        end do
        if (first < len(text)) call b%files%read(text(first + 2:))
    end subroutine read_state

    pure integer function count_lines(text, letter) result(n)
        character(len=*), intent(in) :: text
        character, intent(in) :: letter
        integer :: first
        n = 0
        first = 1
        do while (first <= len(text))
            if (text(first:first) == 'F') return
            if (text(first:first) == letter) n = n + 1
            first = first + index(text(first:), LINE)
        end do
    end function count_lines

    subroutine cut(text, parts)
        character(len=*), intent(in) :: text
        type(string_list_t), intent(out) :: parts
        integer :: first, n
        first = 1
        do
            n = index(text(first:), TAB)
            if (n == 0) exit
            call parts%push(text(first:first + n - 2))
            first = first + n
        end do
        call parts%push(text(first:))
    end subroutine cut

    subroutine build_finish(b)
        !! Keeps the state for the next run. The lock stays, see `build_leave`.
        type(build_t), intent(inout) :: b
        character(len=:), allocatable :: text, files
        type(status_t) :: status
        type(str_map_t) :: written
        integer :: k, i
        if (b%is_changed) then
            text = 'C' // b%compiler%identity // LINE
            do k = 1, b%n_actions
                if (b%actions(k)%state /= DONE) cycle
                call written%set(b%actions(k)%output, 1_int64)
                text = text // 'A' // b%actions(k)%output // TAB // b%actions(k)%key
                do i = 1, size(b%actions(k)%products)
                    text = text // TAB // b%actions(k)%products(i)%path // TAB // b%actions(k)%products(i)%hash // TAB // &
                        short_stamp(b%actions(k)%products(i)%path)
                end do
                text = text // LINE
            end do
            ! results that this run did not ask for
            do k = 1, size(b%known)
                if (written%has(b%known(k)%output)) cycle
                text = text // 'A' // b%known(k)%output // TAB // b%known(k)%key
                do i = 1, size(b%known(k)%products)
                    text = text // TAB // b%known(k)%products(i)%path // TAB // b%known(k)%products(i)%hash // TAB // &
                        b%known(k)%stamps%items(i)%s
                end do
                text = text // LINE
            end do
            call b%files%write(files)
            call file_write_all(b%state_path, text // 'F' // LINE // files, status)
            call store_trim()
        end if
    end subroutine build_finish

    subroutine build_leave(b)
        type(build_t), intent(inout) :: b
        type(status_t) :: status
        call file_close(b%lock, status)
    end subroutine build_leave

    function build_hash_of(b, a) result(hash)
        !! Of the program that action `a` links. Empty if it could not.
        type(build_t), intent(in) :: b
        integer, intent(in) :: a
        character(len=:), allocatable :: hash
        integer :: k
        hash = ''
        if (a == 0) return
        if (b%actions(a)%state /= DONE) return
        do k = 1, size(b%actions(a)%products)
            if (b%actions(a)%products(k)%path == b%actions(a)%output) hash = b%actions(a)%products(k)%hash
        end do
    end function build_hash_of

end module fo_build
