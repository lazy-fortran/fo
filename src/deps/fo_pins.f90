module fo_pins
    !! Commits that a project pins of other repositories, in fpm.toml and in
    !! CMake files. `fo update --pins` raises them and tests, and
    !! `fo test --users` tests the users of a library before it lands.
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_dep_update, only: dep_update_run
    use fo_fs, only: fs_canonical_path, fs_make_dir, fs_remove_tree
    use fo_process, only: process_self_executable
    use fo_util, only: make_tmpfile, delete_tmpfile
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, split, strip, replace_all, starts_with
    use fortstd_system, only: file_read_all, file_write_all, folder_open, folder_close
    implicit none
    private

    public :: pin_t, pins_find, pin_as_path, repository_name, pins_command, users_command

    type :: pin_t
        character(len=:), allocatable :: url
        character(len=:), allocatable :: revision
    end type pin_t

    type :: project_t
        character(len=:), allocatable :: folder
        character(len=:), allocatable :: repository     ! as by `repository_name`
        type(pin_t), allocatable :: pins(:)
        logical :: done = .false.
    end type project_t

    integer, parameter :: REVISION_LENGTH = 40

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
        integer :: k

        failed = .true.
        after = ''
        k = 1
        do while (k <= arguments%n)
            select case (arguments%items(k)%s)
            case ('--only', '--then')
                if (k == arguments%n) then
                    call complain('update: '//arguments%items(k)%s//' needs a value')
                    return
                end if
                if (arguments%items(k)%s == '--only') then
                    names = split(arguments%items(k + 1)%s, ',')
                else
                    after = arguments%items(k + 1)%s
                end if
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
            call project_raise(projects(k), names, after, failed)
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
        project%repository = ''
        if (.not. failed) project%repository = repository_name(output)
        call project_pins(project%folder, project%pins, failed)
    end subroutine project_read

    subroutine project_pins(folder, pins, failed)
        character(len=*), intent(in) :: folder
        type(pin_t), allocatable, intent(out) :: pins(:)
        logical, intent(out) :: failed
        type(string_list_t) :: files
        type(pin_t), allocatable :: more(:)
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer :: k

        allocate (pins(0))
        call pin_files(folder, files, failed)
        do k = 1, files%n
            if (failed) return
            call file_read_all(files%items(k)%s, text, status)
            failed = .not. status%ok()
            if (failed) then
                call complain('update: '//status%message)
                return
            end if
            call pins_find(text, more)
            pins = [pins, more]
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
            '*.cmake', output, failed)
        if (failed) then
            call complain('update: '//folder//' is no Git working copy')
            return
        end if
        names = split(output, new_line('a'))
        do k = 1, names%n
            if (len(names%items(k)%s) > 0) call files%push(folder//'/'//names%items(k)%s)
        end do
    end subroutine pin_files

    subroutine project_raise(project, names, after, failed)
        type(project_t), intent(in) :: project
        type(string_list_t), intent(in) :: names
        character(len=*), intent(in) :: after
        logical, intent(out) :: failed
        type(string_list_t) :: old, new, files, shell
        type(status_t) :: status
        character(len=:), allocatable :: repository, output, text, changed
        character(len=1024) :: problem
        integer :: k, j, n_deps
        logical :: refreshed

        call say(project%folder)
        do k = 1, size(project%pins)
            repository = repository_name(project%pins(k)%url)
            if (names%n > 0) then
                if (.not. names%has(repository(index(repository, '/', back=.true.) + 1:))) cycle
            else if (owner_of(repository) /= owner_of(project%repository)) then
                cycle
            end if
            if (old%has(project%pins(k)%revision)) cycle
            call git(project%folder, 'ls-remote '//project%pins(k)%url//' HEAD', output, failed)
            if (.not. failed) failed = len(output) < REVISION_LENGTH
            if (failed) then
                call complain('update: cannot read '//project%pins(k)%url)
                return
            end if
            output = output(:REVISION_LENGTH)
            if (output == project%pins(k)%revision) cycle
            call old%push(project%pins(k)%revision)
            call new%push(output)
            call say('  '//repository(index(repository, '/', back=.true.) + 1:)//' '// &
                old%items(old%n)%s(:12)//' -> '//output(:12))
        end do

        call pin_files(project%folder, files, failed)
        if (failed) return
        if (old%n > 0) then
            ! fpm keeps an old checkout after its pin changed.
            call dep_update_run(project%folder, n_deps, refreshed, problem)
            failed = len_trim(problem) > 0
            if (failed) then
                call complain('update: '//trim(problem))
                return
            end if
            do k = 1, files%n
                call file_read_all(files%items(k)%s, text, status)
                changed = text
                do j = 1, old%n
                    changed = replace_all(changed, old%items(j)%s, new%items(j)%s)
                end do
                if (status%ok() .and. changed /= text) &
                    call file_write_all(files%items(k)%s, changed, status)
                failed = .not. status%ok()
                if (failed) then
                    call complain('update: '//status%message)
                    return
                end if
            end do
        else
            ! Pins that an earlier run raised and that never passed are tested again.
            call git(project%folder, 'diff --name-only HEAD -- fpm.toml */fpm.toml '// &
                'CMakeLists.txt */CMakeLists.txt *.cmake', output, failed)
            if (failed) return
            if (len(output) == 0) then
                call say('  nothing to raise')
                return
            end if
        end if

        call run_own(project%folder, 'test', failed)
        if (failed) then
            call complain('update: tests failed with the new pins in '//project%folder)
            return
        end if
        if (len(after) == 0) return
        call shell%push('-c')
        call shell%push(after)
        call run_in(project%folder, 'sh', shell, failed)
        if (failed) call complain('update: --then failed in '//project%folder)
    end subroutine project_raise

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
            if (.not. bad) call run_own(copy, 'test', bad)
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

    subroutine run_own(folder, command, failed)
        character(len=*), intent(in) :: folder, command
        logical, intent(out) :: failed
        character(len=4096) :: own
        type(string_list_t) :: words
        logical :: found

        call process_self_executable(own, found)
        failed = .not. found
        call words%push(command)
        if (found) call run_in(folder, trim(own), words, failed)
    end subroutine run_own

    subroutine run_in(folder, program, words, failed)
        character(len=*), intent(in) :: folder, program
        type(string_list_t), intent(in) :: words
        logical, intent(out) :: failed
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status, closing
        integer :: k

        flush (output_unit)
        job%program = program
        do k = 1, words%n
            call job%arguments%push(words%items(k)%s)
        end do
        call folder_open(job%folder, folder, status)
        if (status%ok()) call program_run(job, result, status)
        failed = .not. status%ok()
        if (failed) then
            call complain(status%message)
        else
            failed = result%exit_code /= 0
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
