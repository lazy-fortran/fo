module fo_fetch
    !! Other packages at one commit each, once per user: `~/.cache/fo/git/NAME-COMMIT`.
    use fo_text, only: environment, LINE, stop_with
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: replace_all, split, string_list_t
    use fortstd_system, only: file_exists, file_read_all, file_write_all, folder_create, folder_list, folder_remove_tree, &
        KIND_FILE, KIND_FOLDER, name_rename, random_name, file_set_permissions
    implicit none
    private
    character(len=*), parameter :: HEADS = 'build/fo/heads'

    public :: cache_folder, fetch_commit, forget_heads, git, newest_commit

contains

    function cache_folder() result(folder)
        character(len=:), allocatable :: folder
        folder = environment('FO_CACHE_DIR')
        if (len(folder) > 0) return
        folder = environment('XDG_CACHE_HOME')
        if (len(folder) == 0) folder = environment('HOME') // '/.cache'
        folder = folder // '/fo'
    end function cache_folder

    subroutine fetch_commit(name, url, commit, branch, folder)
        character(len=*), intent(in) :: name, url, commit, branch
        character(len=:), allocatable, intent(out) :: folder
        character(len=:), allocatable :: wanted, new, suffix, output
        type(status_t) :: status
        logical :: ok
        wanted = commit
        if (len(wanted) == 0) wanted = known_head(url, branch)
        folder = cache_folder() // '/git/' // name // '-' // wanted(:min(16, len(wanted)))
        if (file_exists(folder // '/fpm.toml')) return
        call random_name(suffix, status)
        new = folder // '.' // suffix
        call folder_create(new, status, parents=.true.)
        if (.not. status%ok()) call stop_with(status%message)
        ! a server gives a single commit only for its full number
        ok = .false.
        call git(new, 'init -q', output, ok)
        if (ok .and. len(wanted) == 40) then
            call git(new, 'fetch -q --depth 1 ' // url // ' ' // wanted, output, ok)
        else
            ok = .false.
        end if
        if (.not. ok) call git(new, 'fetch -q --tags ' // url // ' +refs/heads/*:refs/remotes/origin/*', output, ok)
        if (ok) call git(new, '-c advice.detachedHead=false checkout -q ' // wanted, output, ok)
        if (ok .and. .not. file_exists(new // '/fpm.toml')) then
            ok = .false.
            output = 'It has no fpm.toml.'
        end if
        if (.not. ok) then
            call folder_remove_tree(new, status)
            call stop_with('cannot fetch ' // name // ' from ' // url // ' at ' // wanted // LINE // output)
        end if
        call folder_remove_tree(new // '/.git', status)
        call protect(new)
        call name_rename(new, folder, status, replace=.false.)
        if (.not. status%ok()) then
            call folder_remove_tree(new, status)        ! another fo was faster
            if (.not. file_exists(folder // '/fpm.toml')) call stop_with('cannot write ' // folder)
        end if
    end subroutine fetch_commit

    recursive subroutine protect(folder)
        !! All projects share these files, so nobody edits them by mistake.
        character(len=*), intent(in) :: folder
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        integer :: k
        call folder_list(folder, names, kinds, status)
        do k = 1, names%n
            if (kinds(k) == KIND_FOLDER) call protect(folder // '/' // names%items(k)%s)
            if (kinds(k) == KIND_FILE) call file_set_permissions(folder // '/' // names%items(k)%s, int(o'444'), status)
        end do
    end subroutine protect

    function known_head(url, branch) result(commit)
        !! For a dependency without a commit: the newest one at the first build,
        !! until `fo update`.
        character(len=*), intent(in) :: url, branch
        character(len=:), allocatable :: commit, text
        type(string_list_t) :: lines
        type(status_t) :: status
        integer :: k
        call file_read_all(HEADS, text, status)
        if (.not. status%ok()) text = ''
        lines = split(text, LINE)
        do k = 1, lines%n
            if (index(lines%items(k)%s, url // ' ' // branch // ' ') == 1) then
                commit = lines%items(k)%s(len(url // branch) + 3:)
                return
            end if
        end do
        commit = newest_commit(url, branch)
        if (len(commit) == 0) call stop_with('no answer from ' // url)
        call folder_create('build/fo', status, parents=.true.)
        call file_write_all(HEADS, text // url // ' ' // branch // ' ' // commit // LINE, status)
    end function known_head

    subroutine forget_heads()
        type(status_t) :: status
        call file_write_all(HEADS, '', status)
    end subroutine forget_heads

    function newest_commit(url, branch) result(commit)
        !! Of the branch or tag, or of the main branch. Empty without an answer.
        character(len=*), intent(in) :: url, branch
        character(len=:), allocatable :: commit, output
        logical :: ok
        integer :: last
        commit = ''
        if (len(branch) == 0) then
            call git('', 'ls-remote ' // url // ' HEAD', output, ok)
        else
            call git('', 'ls-remote ' // url // ' ' // branch // ' ' // branch // '^{}', output, ok)
        end if
        if (.not. ok .or. len(output) < 40) return
        ! of a tag with a message the last line names the commit
        last = index(output(:len(output) - 1), LINE, back=.true.)
        commit = output(last + 1:last + 40)
    end function newest_commit

    subroutine git(folder, arguments, output, ok)
        !! `arguments` are separated by blanks. achar(31) stands for one inside.
        character(len=*), intent(in) :: folder, arguments
        character(len=:), allocatable, intent(out) :: output
        logical, intent(out) :: ok
        character(len=:), allocatable :: error
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        type(string_list_t) :: environment_
        integer :: k
        job%program = 'git'
        job%arguments = split(arguments, ' ')
        if (len(folder) > 0) then
            job%arguments = string_list_t()
            call job%arguments%push('-C')
            call job%arguments%push(folder)
            ! no hooks of the user in a folder of fo
            call job%arguments%push('-c')
            call job%arguments%push('core.hooksPath=/dev/null')
            environment_ = split(arguments, ' ')
            do k = 1, environment_%n
                call job%arguments%push(environment_%items(k)%s)
            end do
        end if
        do k = 1, job%arguments%n
            job%arguments%items(k)%s = replace_all(job%arguments%items(k)%s, achar(31), ' ')
        end do
        call environment_copy(environment_)
        allocate (job%environment, source=environment_)
        call environment_set(job%environment, 'GIT_TERMINAL_PROMPT', '0')
        call environment_set(job%environment, 'GIT_DIR')
        call environment_set(job%environment, 'GIT_WORK_TREE')
        call environment_set(job%environment, 'GIT_INDEX_FILE')
        call program_run(job, result, status, output=output, error=error, limit=600000000000_8)
        ok = status%ok() .and. result%exit_code == 0
        if (.not. status%ok()) output = status%message
        if (status%ok() .and. .not. ok) output = output // error
    end subroutine git

end module fo_fetch
