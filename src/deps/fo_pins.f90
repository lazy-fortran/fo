module fo_pins
    !! Commits that a project pins of other repositories, in fpm.toml and in
    !! CMake files, or as NAME_COMMIT in the Makefile. `fo update --pins` raises
    !! them and tests, `fo build` and `fo test` do so by themselves in a project
    !! with `raise-pins = true`, and `fo test --users` tests the users of a
    !! library before it lands.
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit, int64
    use fo_dep_update, only: dep_update_run
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse
    use fo_fs, only: fs_canonical_path, fs_lock_stale, fs_make_dir, fs_mkdir_excl, fs_remove_tree, fs_write_text
    use fo_process, only: process_getpid, process_self_executable
    use fo_util, only: int_text, make_tmpfile, delete_tmpfile
    use fortstd_program, only: event_t, job_t, program_result_t, program_run, program_t, queue_t, &
        EVENT_CLOSED, EVENT_DATA, EVENT_NONE, STREAM_NOTHING, STREAM_OUTPUT, STREAM_PIPE, &
        environment_copy, environment_set, program_close, program_start, queue_close, queue_open, &
        queue_read, queue_wait, stream_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, string_t, split, strip, replace_all, starts_with
    use fortstd_system, only: file_read_all, file_write_all, folder_open, folder_close, time_now, time_steady
    implicit none
    private

    public :: pin_t, pins_find, pin_as_path, repository_name, pins_command, users_command, &
        pins_follow

    type :: pin_t
        character(len=:), allocatable :: url
        character(len=:), allocatable :: revision
    end type pin_t

    type :: project_t
        character(len=:), allocatable :: folder
        character(len=:), allocatable :: address        ! of its remote, or empty
        character(len=:), allocatable :: repository     ! as by `repository_name`
        type(pin_t), allocatable :: pins(:)
        logical :: done = .false.
    end type project_t

    integer, parameter :: WAITING = 0, KNOWN_BROKEN = 1, RAISED = 2, BROKEN = 3

    type :: newer_t
        !! A pin whose repository has a newer commit.
        character(len=:), allocatable :: name, old, new
        character(len=:), allocatable :: reason     ! first error with it
        integer :: state = WAITING
        integer :: n_before = 0                     ! raised ones at its last try
    end type newer_t

    type :: trial_t
        !! What has to pass with raised pins.
        type(string_list_t) :: flags                ! of the build
        logical :: is_tested = .false.              ! by `fo test` too
        character(len=:), allocatable :: command    ! or a command of the shell
        logical :: refresh = .false.                ! drop the checkouts first
        logical :: is_shown = .false.
        character(len=:), allocatable :: memory     ! file that keeps an unfinished try
    end type trial_t

    type :: texts_t
        !! The files with pins as they were and as they became.
        type(string_list_t) :: before, after
    end type texts_t

    integer, parameter :: REVISION_LENGTH = 40
    integer(int64), parameter :: SECOND = 1000000000_int64
    ! A build waits this long for the newest commits and asks again after the pause.
    integer(int64), parameter :: BUILD_LIMIT = SECOND, PAUSE = 300*SECOND
    integer(int64), parameter :: COMMAND_LIMIT = 60*SECOND

contains

    subroutine pins_find(text, pins)
        !! Every address of a repository with the full commit that follows it.
        !! Tags, branches and short commits are no pins.
        character(len=*), intent(in) :: text
        type(pin_t), allocatable, intent(out) :: pins(:)
        type(string_list_t) :: words
        character(len=:), allocatable :: url, key
        integer :: k

        allocate (pins(0))
        call words_of(text, words)
        url = ''
        key = ''
        do k = 1, words%n
            associate (word => words%items(k)%s)
                select case (key)
                case ('git', 'GIT_REPOSITORY')
                    url = word
                case ('rev', 'GIT_TAG')
                    if (len(url) > 0 .and. is_revision(word)) pins = [pins, pin_t(url, word)]
                    url = ''
                case ('tag', 'branch')
                    url = ''
                end select
                key = word
            end associate
        end do
    end subroutine pins_find

    subroutine makefile_pins(text, address, pins)
        !! NAME_COMMIT := commit stands for the repository `name` beside `address`.
        character(len=*), intent(in) :: text, address
        type(pin_t), allocatable, intent(out) :: pins(:)
        character(len=*), parameter :: ENDING = '_COMMIT'
        type(string_list_t) :: words
        character(len=:), allocatable :: name
        integer :: k, i, at

        allocate (pins(0))
        call words_of(text, words)
        do k = 3, words%n
            if (.not. is_revision(words%items(k)%s)) cycle
            name = words%items(k - 2)%s
            if (words%items(k - 1)%s /= ':' .or. len(name) <= len(ENDING)) cycle
            if (name(len(name) - len(ENDING) + 1:) /= ENDING) cycle
            name = name(:len(name) - len(ENDING))
            do i = 1, len(name)
                at = index('ABCDEFGHIJKLMNOPQRSTUVWXYZ', name(i:i))
                if (at > 0) name(i:i) = achar(iachar('a') + at - 1)
            end do
            pins = [pins, pin_t(address(:scan(address, '/', back=.true.))//name, words%items(k)%s)]
        end do
    end subroutine makefile_pins

    subroutine words_of(text, words)
        !! What stands between blanks, quotes, braces, brackets, commas and
        !! equals signs, without comments.
        character(len=*), intent(in) :: text
        type(string_list_t), intent(out) :: words
        character(len=*), parameter :: BETWEEN = ' "''{}(),='//achar(9)//achar(10)//achar(13)
        integer :: first, k
        logical :: comment

        first = 0
        comment = .false.
        do k = 1, len(text)
            if (comment) then
                comment = text(k:k) /= achar(10)
            else if (index(BETWEEN, text(k:k)) > 0) then
                if (first > 0) call words%push(text(first:k - 1))
                first = 0
            else if (first == 0) then
                comment = text(k:k) == '#'
                if (.not. comment) first = k
            end if
        end do
        if (first > 0) call words%push(text(first:))
    end subroutine words_of

    pure logical function is_revision(word)
        character(len=*), intent(in) :: word

        is_revision = len(word) == REVISION_LENGTH .and. &
            verify(word, '0123456789abcdef') == 0
    end function is_revision

    pure function repository_name(url) result(name)
        !! One name for all addresses of a repository: host/owner/name.
        character(len=*), intent(in) :: url
        character(len=:), allocatable :: name
        integer :: k

        name = url
        k = index(name, '://')
        if (k > 0) then
            name = name(k + 3:)
        else
            k = index(name, ':')
            if (k > 0 .and. index(name(:max(k, 1)), '/') == 0) name(k:k) = '/'
        end if
        k = index(name, '@')
        if (k > 0 .and. k < scan(name, '/')) name = name(k + 1:)
        if (len(name) > 1) then
            if (name(len(name):) == '/') name = name(:len(name) - 1)
        end if
        if (len(name) > 4) then
            if (name(len(name) - 3:) == '.git') name = name(:len(name) - 4)
        end if
    end function repository_name

    pure function owner_of(repository) result(owner)
        character(len=*), intent(in) :: repository
        character(len=:), allocatable :: owner

        owner = repository(:max(index(repository, '/', back=.true.) - 1, 0))
    end function owner_of

    function pin_as_path(text, repository, folder) result(changed)
        !! fpm.toml with the dependency on `repository` taken from `folder`.
        character(len=*), intent(in) :: text, repository, folder
        character(len=:), allocatable :: changed
        type(pin_t), allocatable :: pins(:)
        integer :: at, first, last, k

        changed = text
        call pins_find(text, pins)
        do k = 1, size(pins)
            if (repository_name(pins(k)%url) /= repository) cycle
            at = index(changed, '"'//pins(k)%url//'"')
            if (at == 0) cycle
            first = index(changed(:at), '{', back=.true.)
            last = index(changed(at:), '}')
            if (first == 0 .or. last == 0) cycle
            changed = changed(:first)//' path = "'//folder//'" '//changed(at + last - 1:)
        end do
    end function pin_as_path

    ! raising

    subroutine pins_command(arguments, failed)
        !! `arguments` follow `fo update --pins`.
        type(string_list_t), intent(in) :: arguments
        logical, intent(out) :: failed
        type(project_t), allocatable :: projects(:)
        type(string_list_t) :: names, folders
        character(len=:), allocatable :: after
        type(string_list_t) :: known
        type(trial_t) :: trial
        logical :: is_working
        integer :: k

        failed = .true.
        after = ''
        is_working = .false.
        k = 1
        do while (k <= arguments%n)
            select case (arguments%items(k)%s)
            case ('--working')
                is_working = .true.
            case ('--only', '--then', '--broken', '--test')
                if (k == arguments%n) then
                    call complain('update: '//arguments%items(k)%s//' needs a value')
                    return
                end if
                select case (arguments%items(k)%s)
                case ('--only')
                    names = split(arguments%items(k + 1)%s, ',')
                case ('--broken')
                    known = split(arguments%items(k + 1)%s, ',')
                case ('--test')
                    trial%command = arguments%items(k + 1)%s
                case default
                    after = arguments%items(k + 1)%s
                end select
                k = k + 1
            case default
                if (starts_with(arguments%items(k)%s, '-')) then
                    call complain('update: unknown option '//arguments%items(k)%s)
                    return
                end if
                call folders%push(arguments%items(k)%s)
            end select
            k = k + 1
        end do
        if (folders%n == 0) call folders%push('.')

        allocate (projects(folders%n))
        do k = 1, folders%n
            call project_read(folders%items(k)%s, projects(k), failed)
            if (failed) return
        end do
        ! A library before its users, so that they get the commit just made.
        do
            k = next_project(projects)
            if (k == 0) exit
            if (is_working) then
                call project_raise_working(projects(k), names, known, trial, after, failed)
            else
                call project_raise(projects(k), names, trial, after, failed)
            end if
            if (failed) return
            projects(k)%done = .true.
        end do
    end subroutine pins_command

    integer function next_project(projects) result(next)
        !! One that uses no other which is still to do. With a cycle, any.
        type(project_t), intent(in) :: projects(:)
        integer :: k, j, i
        logical :: waits

        next = 0
        do k = 1, size(projects)
            if (projects(k)%done) cycle
            waits = .false.
            do j = 1, size(projects)
                if (j == k .or. projects(j)%done) cycle
                do i = 1, size(projects(k)%pins)
                    if (repository_name(projects(k)%pins(i)%url) == projects(j)%repository) &
                        waits = .true.
                end do
            end do
            if (.not. waits) then
                next = k
                return
            end if
            if (next == 0) next = k
        end do
    end function next_project

    subroutine project_read(name, project, failed)
        character(len=*), intent(in) :: name
        type(project_t), intent(out) :: project
        logical, intent(out) :: failed
        character(len=:), allocatable :: output

        project%folder = trim(fs_canonical_path(name))
        call git(project%folder, 'config remote.origin.url', output, failed)
        ! A project without a remote still has pins to raise by name.
        project%address = ''
        if (.not. failed) project%address = output
        project%repository = repository_name(project%address)
        call project_pins(project, failed)
    end subroutine project_read

    subroutine project_pins(project, failed)
        type(project_t), intent(inout) :: project
        logical, intent(out) :: failed
        type(string_list_t) :: files
        type(pin_t), allocatable :: more(:)
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: k

        allocate (project%pins(0))
        call pin_files(project%folder, files, failed)
        do k = 1, files%n
            if (failed) return
            call file_read_all(files%items(k)%s, text, status)
            failed = .not. status%ok()
            if (failed) then
                call complain('update: '//status%message)
                return
            end if
            if (files%items(k)%s == project%folder//'/Makefile') then
                call makefile_pins(text, project%address, more)
            else
                call pins_find(text, more)
            end if
            project%pins = [project%pins, more]
        end do
    end subroutine project_pins

    subroutine pin_files(folder, files, failed)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(out) :: files
        logical, intent(out) :: failed
        type(string_list_t) :: names
        character(len=:), allocatable :: output
        integer :: k

        call git(folder, 'ls-files -- fpm.toml */fpm.toml CMakeLists.txt */CMakeLists.txt '// &
            '*.cmake Makefile', output, failed)
        if (failed) then
            call complain('update: '//folder//' is no Git working copy')
            return
        end if
        names = split(output, new_line('a'))
        do k = 1, names%n
            if (len(names%items(k)%s) > 0) call files%push(folder//'/'//names%items(k)%s)
        end do
    end subroutine pin_files

    subroutine project_raise(project, names, trial, after, failed)
        !! All pins at once. What fails stays, so that the project can be
        !! adapted to it.
        type(project_t), intent(in) :: project
        type(string_list_t), intent(in) :: names
        type(trial_t), intent(in) :: trial
        character(len=*), intent(in) :: after
        logical, intent(out) :: failed
        type(newer_t), allocatable :: newer(:)
        character(len=:), allocatable :: output
        integer :: k

        call say(project%folder)
        call find_newer(project, names, COMMAND_LIMIT, newer, failed)
        if (failed) return
        do k = 1, size(newer)
            call say('  '//newer(k)%name//' '//newer(k)%old(:12)//' -> '//newer(k)%new(:12))
        end do
        if (size(newer) > 0) then
            call refresh(project%folder, failed)
            if (.not. failed) call pins_replace(project%folder, newer, .false., failed)
            if (failed) return
        else
            ! Pins that an earlier run raised and that never passed are tested again.
            call git(project%folder, 'diff --name-only HEAD -- fpm.toml */fpm.toml '// &
                'CMakeLists.txt */CMakeLists.txt *.cmake Makefile', output, failed)
            if (failed) return
            if (len(output) == 0) then
                call say('  nothing to raise')
                return
            end if
        end if

        if (allocated(trial%command)) then
            call run_shell(project%folder, trial%command, failed)
        else
            call run_own(project%folder, split('test', ' '), failed)
        end if
        if (failed) then
            call complain('update: tests failed with the new pins in '//project%folder)
            return
        end if
        if (len(after) == 0) return
        call run_shell(project%folder, after, failed)
        if (failed) call complain('update: --then failed in '//project%folder)
    end subroutine project_raise

    subroutine project_raise_working(project, names, known, trial, after, failed)
        !! The pins that pass. The others keep their commit and are named with
        !! the first error. `known` are commits that broke the project before.
        type(project_t), intent(in) :: project
        type(string_list_t), intent(in) :: names, known
        type(trial_t), intent(in) :: trial
        character(len=*), intent(in) :: after
        logical, intent(out) :: failed
        type(newer_t), allocatable :: newer(:)
        type(trial_t) :: shown
        integer :: k

        call say(project%folder)
        call find_newer(project, names, COMMAND_LIMIT, newer, failed)
        if (failed) return
        do k = 1, size(newer)
            if (.not. known%has(newer(k)%new)) cycle
            newer(k)%state = KNOWN_BROKEN
            newer(k)%reason = 'as before'
        end do
        if (.not. any(newer%state == WAITING)) then
            call say('  nothing to raise')
            return
        end if
        shown = trial
        shown%refresh = .true.
        shown%is_tested = .true.
        shown%is_shown = .true.
        call raise_working(project%folder, shown, newer, failed)
        if (failed) then
            call complain('update: '//project%folder//' fails with its present pins too')
            return
        end if
        do k = 1, size(newer)
            select case (newer(k)%state)
            case (RAISED)
                call say('  raised '//newer(k)%name//' '//newer(k)%old//' '//newer(k)%new)
            case (KNOWN_BROKEN, BROKEN)
                call say('  broken '//newer(k)%name//' '//newer(k)%old//' '//newer(k)%new//' '// &
                    newer(k)%reason)
            end select
        end do
        if (len(after) == 0 .or. .not. any(newer%state == RAISED)) return
        call run_shell(project%folder, after, failed)
        if (failed) call complain('update: --then failed in '//project%folder)
    end subroutine project_raise_working

    subroutine pins_follow(folder, flags, report)
        !! Before a build of a project with `raise-pins = true` in [extra.fo]:
        !! raises the pins of its owner's repositories to their newest commits
        !! if the project then builds. `report` has a line for what changed and
        !! for what cannot. Without a network nothing happens.
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: flags    ! of the build
        character(len=:), allocatable, intent(out) :: report
        character(len=:), allocatable :: lock

        report = ''
        if (.not. wants_newest(folder)) return
        call fs_make_dir(folder//'/build/fo')
        lock = folder//'/build/fo/pins-lock'
        ! Whoever holds it is raising the same pins.
        if (fs_mkdir_excl(lock) /= 0) then
            if (.not. fs_lock_stale(lock, 60)) return
            call fs_remove_tree(lock)
            if (fs_mkdir_excl(lock) /= 0) return
        end if
        call fs_write_text(lock//'/pid', int_text(process_getpid()))
        call follow(folder, flags, report)
        call fs_remove_tree(lock)
    end subroutine pins_follow

    logical function wants_newest(folder)
        character(len=*), intent(in) :: folder
        type(fpm_config_t), allocatable :: config
        character(len=16) :: locked
        integer :: status

        wants_newest = .false.
        call get_environment_variable('FO_LOCKED', locked, status=status)
        if (status == 0 .and. locked /= '' .and. locked /= '0') return
        inquire (file=folder//'/fpm.toml', exist=wants_newest)
        if (.not. wants_newest) return
        allocate (config)
        call fpm_config_parse(folder, config, status)
        wants_newest = status == 0 .and. config%raise_pins
    end function wants_newest

    subroutine follow(folder, flags, report)
        !! The file `pins` has the time of the last look, the commits that broke
        !! the build and those of a try that was interrupted.
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: flags
        character(len=:), allocatable, intent(inout) :: report
        type(project_t) :: project
        type(newer_t), allocatable :: newer(:), interrupted(:)
        type(trial_t) :: trial
        type(string_list_t) :: known, words, lines, none
        type(status_t) :: status
        character(len=:), allocatable :: text, raised_ones
        integer(int64) :: last
        integer :: k, io
        logical :: failed

        trial%memory = folder//'/build/fo/pins'
        last = 0
        allocate (interrupted(0))
        call file_read_all(trial%memory, text, status)
        if (.not. status%ok()) text = ''
        lines = split(text, new_line('a'))
        do k = 1, lines%n
            words = split(lines%items(k)%s, ' ')
            select case (words%items(1)%s)
            case ('looked')
                read (words%items(2)%s, *, iostat=io) last
                if (io /= 0) last = 0
            case ('broken')
                call known%push(words%items(2)%s)
            case ('trying')
                interrupted = [interrupted, newer_t('', words%items(2)%s, words%items(3)%s, '')]
            end select
        end do
        if (size(interrupted) > 0) then
            call pins_replace(folder, interrupted, .true., failed)
            if (failed) return
        else if (time_now() - last < PAUSE .and. time_now() >= last) then
            return
        end if
        call remember(trial%memory, known)

        call project_read(folder, project, failed)
        if (failed .or. len(project%repository) == 0) return
        call find_newer(project, none, BUILD_LIMIT, newer, failed)
        if (size(newer) == 0) return
        do k = 1, size(newer)
            if (.not. known%has(newer(k)%new)) cycle
            newer(k)%state = KNOWN_BROKEN
            newer(k)%reason = 'as before'
        end do
        if (any(newer%state == WAITING)) then
            trial%flags = flags
            call raise_working(folder, trial, newer, failed)
            ! The build that follows shows the project's own error.
            if (failed) then
                call remember(trial%memory, known)
                return
            end if
        end if

        raised_ones = ''
        do k = 1, size(newer)
            select case (newer(k)%state)
            case (RAISED)
                raised_ones = raised_ones//', '//newer(k)%name//' '//newer(k)%old(:8)//' -> '// &
                    newer(k)%new(:8)
            case (KNOWN_BROKEN, BROKEN)
                if (.not. known%has(newer(k)%new)) call known%push(newer(k)%new)
                report = report//'fo: '//newer(k)%name//' stays at '//newer(k)%old(:8)//', '// &
                    newer(k)%new(:8)//' breaks the build: '//newer(k)%reason//new_line('a')
            end select
        end do
        if (len(raised_ones) > 0) &
            report = 'fo: raised in fpm.toml: '//raised_ones(3:)//new_line('a')//report
        call remember(trial%memory, known)
    end subroutine follow

    subroutine remember(file, known, trying)
        character(len=*), intent(in) :: file
        type(string_list_t), intent(in) :: known
        type(newer_t), intent(in), optional :: trying(:)
        type(status_t) :: status
        character(len=:), allocatable :: text
        character(len=24) :: now
        integer :: k

        write (now, '(i0)') time_now()
        text = 'looked '//trim(now)//new_line('a')
        do k = 1, known%n
            text = text//'broken '//known%items(k)%s//new_line('a')
        end do
        if (present(trying)) then
            do k = 1, size(trying)
                text = text//'trying '//trying(k)%old//' '//trying(k)%new//new_line('a')
            end do
        end if
        call file_write_all(file, text, status)
    end subroutine remember

    subroutine raise_working(folder, trial, newer, failed)
        !! Tries all pins at once, then each by itself. One that failed is tried
        !! again after others were raised, since it may need them. `failed` says
        !! that the project does not pass with its old pins either.
        character(len=*), intent(in) :: folder
        type(trial_t), intent(in) :: trial
        type(newer_t), intent(inout) :: newer(:)
        logical, intent(out) :: failed
        logical, allocatable :: is_first(:)
        character(len=:), allocatable :: output
        integer :: k, round
        logical :: passed

        failed = .false.
        is_first = newer%state == WAITING
        call attempt(is_first, passed)
        if (.not. passed) then
            call try(folder, trial, failed, output)
            if (failed) return
            if (count(is_first) > 1) then
                do k = 1, size(newer)
                    if (is_first(k)) call attempt_one(k)
                end do
            end if
        end if
        do round = 1, size(newer)
            passed = .false.
            do k = 1, size(newer)
                if (newer(k)%state == RAISED .or. newer(k)%n_before >= count(newer%state == RAISED)) cycle
                call attempt_one(k)
                passed = passed .or. newer(k)%state == RAISED
            end do
            if (.not. passed) exit
        end do

    contains

        subroutine attempt_one(which)
            integer, intent(in) :: which
            logical :: chosen(size(newer)), ignored

            chosen = .false.
            chosen(which) = .true.
            call attempt(chosen, ignored)
        end subroutine attempt_one

        subroutine attempt(chosen, passed)
            logical, intent(in) :: chosen(:)
            logical, intent(out) :: passed
            type(newer_t), allocatable :: tried(:)
            type(string_list_t) :: known
            type(texts_t) :: texts
            integer :: i, before
            logical :: bad

            tried = pack(newer, chosen)
            if (allocated(trial%memory)) then
                do i = 1, size(newer)
                    if (newer(i)%state == KNOWN_BROKEN .or. newer(i)%state == BROKEN) &
                        call known%push(newer(i)%new)
                end do
                call remember(trial%memory, known, tried)
            end if
            before = count(newer%state == RAISED)
            call pins_replace(folder, tried, .false., bad, texts)
            output = 'its pins cannot be written'
            if (.not. bad) call try(folder, trial, bad, output)
            passed = .not. bad
            if (bad) call pins_replace(folder, tried, .true., bad, texts)
            do i = 1, size(newer)
                if (.not. chosen(i)) cycle
                newer(i)%state = merge(RAISED, BROKEN, passed)
                newer(i)%n_before = before
                if (.not. passed) newer(i)%reason = replace_all(first_error(output), folder//'/', '')
            end do
        end subroutine attempt
    end subroutine raise_working

    subroutine try(folder, trial, failed, output)
        character(len=*), intent(in) :: folder
        type(trial_t), intent(in) :: trial
        logical, intent(out) :: failed
        character(len=:), allocatable, intent(out) :: output
        type(job_t) :: job
        type(string_list_t) :: arguments
        integer :: k

        output = ''
        if (trial%refresh) then
            call refresh(folder, failed)
            if (failed) return
        end if
        if (allocated(trial%command)) then
            job%program = 'sh'
            call job%arguments%push('-c')
            call job%arguments%push(trial%command)
            call run_in(folder, job, failed, output)
        else
            ! `fo test` alone passes in a project without tests.
            arguments = split('build --tests', ' ')
            do k = 1, trial%flags%n
                call arguments%push(trial%flags%items(k)%s)
            end do
            call own_job(arguments, job, failed)
            if (failed) return
            call run_in(folder, job, failed, output)
            if (.not. failed .and. trial%is_tested) then
                call own_job(split('test', ' '), job, failed)
                if (.not. failed) call run_in(folder, job, failed, output)
            end if
        end if
        if (trial%is_shown) write (error_unit, '(a)') output
    end subroutine try

    recursive function first_error(output) result(line)
        !! The first line that names an error, with the place before it. fo has
        !! some messages of the compiler only in the log that it names.
        character(len=*), intent(in) :: output
        character(len=:), allocatable :: line
        character(len=*), parameter :: LOG = 'fo: full log: '
        type(string_list_t) :: lines
        type(status_t) :: status
        character(len=:), allocatable :: place, text, more
        integer :: k, colon

        lines = split(output, new_line('a'))
        line = ''
        place = ''
        do k = 1, lines%n
            text = strip(lines%items(k)%s)
            if (len(text) == 0) cycle
            if (starts_with(text, LOG)) then
                call file_read_all(text(len(LOG) + 1:), more, status)
                if (status%ok()) line = first_error(more)
                if (len(line) > 0) return
            end if
            line = text
            colon = index(text, '.f90:')
            if (colon == 0) colon = index(text, '.F90:')
            if (index(text, 'Error:') > 0 .or. index(text, 'ERROR STOP') > 0 .or. &
                index(text, 'FAIL') > 0) then
                if (len(place) > 0 .and. colon == 0) line = place//' '//text
                return
            end if
            if (colon > 0 .and. index(text, ' ') == 0) place = text
        end do
    end function first_error

    ! pins and files

    subroutine find_newer(project, names, limit, newer, failed)
        !! The pins of `names`, or of the project's owner, that are not at the
        !! head of their repository. `failed` if one of them did not answer.
        type(project_t), intent(in) :: project
        type(string_list_t), intent(in) :: names
        integer(int64), intent(in) :: limit
        type(newer_t), allocatable, intent(out) :: newer(:)
        logical, intent(out) :: failed
        type(string_list_t) :: urls, heads, seen
        character(len=:), allocatable :: repository, name
        integer :: k, j

        do k = 1, size(project%pins)
            repository = repository_name(project%pins(k)%url)
            if (names%n > 0) then
                if (.not. names%has(repository(index(repository, '/', back=.true.) + 1:))) cycle
            else if (owner_of(repository) /= owner_of(project%repository)) then
                cycle
            end if
            if (.not. urls%has(project%pins(k)%url)) call urls%push(project%pins(k)%url)
        end do
        call read_heads(project%folder, urls, limit, heads)
        failed = .false.
        allocate (newer(0))
        do j = 1, urls%n
            if (.not. is_revision(heads%items(j)%s)) then
                failed = .true.
                if (limit > BUILD_LIMIT) call complain('update: cannot read '//urls%items(j)%s)
                cycle
            end if
            repository = repository_name(urls%items(j)%s)
            name = repository(index(repository, '/', back=.true.) + 1:)
            do k = 1, size(project%pins)
                associate (pin => project%pins(k))
                    if (pin%url /= urls%items(j)%s .or. pin%revision == heads%items(j)%s) cycle
                    if (seen%has(pin%revision)) cycle
                    call seen%push(pin%revision)
                    newer = [newer, newer_t(name, pin%revision, heads%items(j)%s, '')]
                end associate
            end do
        end do
    end subroutine find_newer

    subroutine read_heads(folder, urls, limit, heads)
        !! The newest commit of each repository, all asked at the same time.
        !! Empty for one that did not answer within `limit` nanoseconds.
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: urls
        integer(int64), intent(in) :: limit
        type(string_list_t), intent(out) :: heads
        type(program_t) :: runs(urls%n)
        type(string_t) :: answers(urls%n)
        type(job_t) :: job
        type(queue_t) :: queue
        type(event_t) :: event
        type(status_t) :: status
        integer(int64) :: deadline
        integer :: k, n_open

        deadline = time_steady() + limit
        do k = 1, urls%n
            answers(k)%s = ''
        end do
        call queue_open(queue, status)
        n_open = 0
        if (status%ok()) then
            job%program = 'git'
            job%output = stream_t(STREAM_PIPE)
            job%error = stream_t(STREAM_NOTHING)
            allocate (job%environment)
            call environment_copy(job%environment)
            call environment_set(job%environment, 'GIT_TERMINAL_PROMPT', '0')
            do k = 1, urls%n
                job%arguments = split('-C', ' ')
                call job%arguments%push(folder)
                call job%arguments%push('ls-remote')
                call job%arguments%push(urls%items(k)%s)
                call job%arguments%push('HEAD')
                call program_start(runs(k), job, status)
                if (.not. status%ok()) cycle
                call queue_read(queue, runs(k)%output, k, status)
                if (status%ok()) n_open = n_open + 1
            end do
        end if
        do while (n_open > 0)
            call queue_wait(queue, event, status, limit=max(0_int64, deadline - time_steady()))
            if (.not. status%ok() .or. event%kind == EVENT_NONE) exit
            if (event%kind == EVENT_DATA) answers(event%tag)%s = answers(event%tag)%s//event%text
            if (event%kind == EVENT_CLOSED) n_open = n_open - 1
        end do
        do k = 1, urls%n
            call program_close(runs(k), status)
            call heads%push(answers(k)%s(:min(REVISION_LENGTH, len(answers(k)%s))))
        end do
        call queue_close(queue, status)
    end subroutine read_heads

    subroutine pins_replace(folder, newer, is_back, failed, texts)
        !! New commits for old ones, or `is_back` old for new. Nothing else in
        !! the files changes. `texts` is kept from the way there for the way
        !! back, since two files can have had different old commits.
        character(len=*), intent(in) :: folder
        type(newer_t), intent(in) :: newer(:)
        logical, intent(in) :: is_back
        logical, intent(out) :: failed
        type(texts_t), intent(inout), optional :: texts
        type(string_list_t) :: files
        type(status_t) :: status
        character(len=:), allocatable :: text, changed
        integer :: k, j

        call pin_files(folder, files, failed)
        if (failed) return
        do k = 1, files%n
            call file_read_all(files%items(k)%s, text, status)
            changed = text
            do j = 1, size(newer)
                if (is_back) then
                    changed = replace_all(changed, newer(j)%new, newer(j)%old)
                else
                    changed = replace_all(changed, newer(j)%old, newer(j)%new)
                end if
            end do
            if (present(texts)) then
                if (.not. is_back) then
                    call texts%before%push(text)
                    call texts%after%push(changed)
                else if (texts%after%n >= k) then
                    if (texts%after%items(k)%s == text) changed = texts%before%items(k)%s
                end if
            end if
            if (status%ok() .and. changed /= text) &
                call file_write_all(files%items(k)%s, changed, status)
            failed = .not. status%ok()
            if (failed) then
                call complain('update: '//status%message)
                return
            end if
        end do
    end subroutine pins_replace

    subroutine refresh(folder, failed)
        !! fpm keeps an old checkout after its pin changed.
        character(len=*), intent(in) :: folder
        logical, intent(out) :: failed
        character(len=1024) :: problem
        integer :: n_deps
        logical :: refreshed

        call dep_update_run(folder, n_deps, refreshed, problem)
        failed = len_trim(problem) > 0
        if (failed) call complain('update: '//trim(problem))
    end subroutine refresh

    ! testing the users

    subroutine users_command(users, failed)
        !! Runs the tests of the projects in `users`, as their last commit has
        !! them, with this project in place of the pinned commit.
        type(string_list_t), intent(in) :: users
        logical, intent(out) :: failed
        type(project_t) :: library, user
        type(string_list_t) :: words
        type(status_t) :: status
        character(len=:), allocatable :: text, changed, copy, output, broken
        character(len=512) :: scratch
        integer :: k
        logical :: bad

        call project_read('.', library, failed)
        if (failed) return
        failed = len(library%repository) == 0
        if (failed) then
            call complain('test: this project has no remote, so its users cannot be recognised')
            return
        end if
        if (users%n == 0) then
            failed = .true.
            call complain('test: --users needs the folders of projects')
            return
        end if
        broken = ''
        do k = 1, users%n
            call project_read(users%items(k)%s, user, bad)
            if (bad) exit
            call make_tmpfile('fo-user', scratch)
            call delete_tmpfile(scratch)
            copy = trim(scratch)//'/'//user%folder(index(user%folder, '/', back=.true.) + 1:)
            call fs_make_dir(trim(scratch))
            words = split('clone -q --shared', ' ')
            call words%push(user%folder)
            call words%push(copy)
            call git_words('.', words, output, bad)
            if (bad) then
                call complain('test: cannot copy '//user%folder)
                exit
            end if
            call file_read_all(copy//'/fpm.toml', text, status)
            changed = ''
            if (status%ok()) changed = pin_as_path(text, library%repository, library%folder)
            if (.not. status%ok() .or. changed == text) then
                call say(user%folder//': does not pin this project')
                call fs_remove_tree(trim(scratch))
                cycle
            end if
            call file_write_all(copy//'/fpm.toml', changed, status)
            bad = .not. status%ok()
            call say(user%folder)
            if (.not. bad) call run_own(copy, split('test', ' '), bad)
            if (bad) then
                broken = broken//new_line('a')//'  '//user%folder//' (copy in '//copy//')'
            else
                call fs_remove_tree(trim(scratch))
            end if
            bad = .false.
        end do
        failed = bad .or. len(broken) > 0
        if (len(broken) > 0) call complain('test: these users fail:'//broken)
    end subroutine users_command

    ! programs

    subroutine git(folder, words, output, failed)
        !! `words` has no blanks within a word.
        character(len=*), intent(in) :: folder, words
        character(len=:), allocatable, intent(out) :: output
        logical, intent(out) :: failed

        call git_words(folder, split(words, ' '), output, failed)
    end subroutine git

    subroutine git_words(folder, words, output, failed)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: words
        character(len=:), allocatable, intent(out) :: output
        logical, intent(out) :: failed
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        integer :: k

        job%program = 'git'
        call job%arguments%push('-C')
        call job%arguments%push(folder)
        do k = 1, words%n
            call job%arguments%push(words%items(k)%s)
        end do
        call program_run(job, result, status, output=output)
        failed = .not. status%ok()
        if (.not. failed) failed = result%exit_code /= 0
        if (.not. allocated(output)) output = ''
        output = strip(output)
    end subroutine git_words

    subroutine own_job(arguments, job, failed)
        type(string_list_t), intent(in) :: arguments
        type(job_t), intent(out) :: job
        logical, intent(out) :: failed
        character(len=4096) :: own
        logical :: found

        call process_self_executable(own, found)
        failed = .not. found
        if (failed) then
            call complain('cannot find its own program')
            return
        end if
        job%program = trim(own)
        job%arguments = arguments
    end subroutine own_job

    subroutine run_own(folder, arguments, failed)
        character(len=*), intent(in) :: folder
        type(string_list_t), intent(in) :: arguments
        logical, intent(out) :: failed
        type(job_t) :: job

        call own_job(arguments, job, failed)
        if (.not. failed) call run_in(folder, job, failed)
    end subroutine run_own

    subroutine run_shell(folder, command, failed)
        character(len=*), intent(in) :: folder, command
        logical, intent(out) :: failed
        type(job_t) :: job

        job%program = 'sh'
        call job%arguments%push('-c')
        call job%arguments%push(command)
        call run_in(folder, job, failed)
    end subroutine run_shell

    subroutine run_in(folder, job, failed, output)
        !! With `output` its output and errors go there. An fo that it starts
        !! keeps the pins.
        character(len=*), intent(in) :: folder
        type(job_t), intent(inout) :: job
        logical, intent(out) :: failed
        character(len=:), allocatable, intent(out), optional :: output
        type(program_result_t) :: result
        type(status_t) :: status, closing

        flush (output_unit)
        if (present(output)) job%error = stream_t(STREAM_OUTPUT)
        allocate (job%environment)
        call environment_copy(job%environment)
        call environment_set(job%environment, 'FO_LOCKED', '1')
        call folder_open(job%folder, folder, status)
        if (status%ok()) call program_run(job, result, status, output=output)
        failed = .not. status%ok()
        if (failed) then
            call complain(status%message)
        else
            failed = result%exit_code /= 0
        end if
        if (present(output)) then
            if (.not. allocated(output)) output = ''
        end if
        call folder_close(job%folder, closing)
    end subroutine run_in

    subroutine say(text)
        character(len=*), intent(in) :: text

        write (output_unit, '(a)') text
        flush (output_unit)
    end subroutine say

    subroutine complain(text)
        character(len=*), intent(in) :: text

        write (error_unit, '(a)') 'fo: '//text
    end subroutine complain

end module fo_pins
