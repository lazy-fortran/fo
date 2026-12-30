module fo_push
    !! Tests what is pushed before it leaves this computer. `fo hook` makes git
    !! start `fo push` with every push of a repository.
    use fo_fetch, only: cache_folder, git
    use fo_store, only: product_t, store_find, store_note, store_open
    use fo_text, only: base_name, LINE, say, stop_with, words
    use fortstd_hash, only: sha256_string
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: split, string_list_t
    use fortstd_system, only: file_exists, folder_create, folder_open, file_write_all, file_set_permissions, file_lock, &
        file_open, file_t, CREATE_IF_MISSING, OPEN_READ_WRITE, program_own, system_name, folder_close
    implicit none
    private

    public :: hook_install, push_check

contains

    subroutine hook_install()
        !! In the settings of the repository, where newer versions of git run it
        !! beside other hooks, else as a file.
        character(len=:), allocatable :: output, folder
        type(string_list_t) :: parts
        type(status_t) :: status
        logical :: ok
        integer :: major, minor
        call git('', 'version', output, ok)
        if (.not. ok) call stop_with('no git')
        parts = split(output(13:), '.')
        read (parts%items(1)%s, *) major
        read (parts%items(2)%s, *) minor
        if (major > 2 .or. minor >= 54) then
            call git('', 'config hook.fo.event pre-push', output, ok)
            if (ok) call git('', 'config hook.fo.command fo' // achar(31) // 'push', output, ok)
            if (.not. ok) call stop_with(output)
        else
            call git('', 'rev-parse --git-path hooks/pre-push', folder, ok)
            if (.not. ok) call stop_with(folder)
            folder = folder(:len(folder) - 1)
            if (file_exists(folder)) call stop_with(folder // ' exists. Add the line: fo push "$@"')
            call file_write_all(folder, '#!/bin/sh' // LINE // 'exec fo push "$@"' // LINE, status)
            if (.not. status%ok()) call stop_with(status%message)
            call file_set_permissions(folder, int(o'755'), status)
        end if
        call say('Each push is tested now. Branches whose name starts with wip/ are not.')
    end subroutine hook_install

    subroutine push_check(input)
        !! `input` has a line for each branch: its name here, its commit, its
        !! name there, the commit there.
        character(len=*), intent(in) :: input
        type(string_list_t) :: lines, parts
        integer :: k
        lines = split(input, LINE)
        do k = 1, lines%n
            parts = split(lines%items(k)%s, ' ')
            if (parts%n < 4) cycle
            if (verify(parts%items(2)%s, '0') == 0) cycle               ! a branch goes
            if (index(parts%items(3)%s, 'refs/heads/') /= 1) cycle
            if (index(parts%items(3)%s, 'refs/heads/wip/') == 1) cycle
            call check_commit(parts%items(2)%s)
        end do
    end subroutine push_check

    subroutine check_commit(commit)
        character(len=*), intent(in) :: commit
        character(len=:), allocatable :: output, tree, top, folder, note, own
        character(len=64) :: hex
        type(product_t), allocatable :: products(:)
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        type(file_t) :: lock
        logical :: ok, found
        call git('', 'rev-parse --show-toplevel', top, ok)
        if (.not. ok) call stop_with(top)
        top = top(:len(top) - 1)
        call git('', 'cat-file -e ' // commit // ':fpm.toml', output, ok)
        if (.not. ok) call git('', 'cat-file -e ' // commit // ':CMakeLists.txt', output, ok)
        if (.not. ok) return
        call git('', 'fetch -q origin', output, ok)
        call git('', 'rev-parse -q --verify origin/HEAD', output, found)
        if (ok .and. found) then
            call git('', 'merge-base --is-ancestor origin/HEAD ' // commit, output, ok)
            if (.not. ok) call stop_with('the main branch has moved. First: git rebase origin/HEAD', 1)
        end if
        call git('', 'rev-parse ' // commit // '^{tree}', tree, ok)
        call store_open()
        hex = sha256_string('tree 1 ' // system_name() // tree)
        call store_find(hex, products, note, found)
        if (found) return
        ! a folder of its own, so that nothing uncommitted takes part
        own = sha256_string(top)
        folder = cache_folder() // '/push/' // base_name(top) // '-' // own(:8)
        call folder_create(folder // '/tree', status, parents=.true.)
        call file_open(lock, folder // '/lock', OPEN_READ_WRITE, status, creation=CREATE_IF_MISSING)
        if (status%ok()) call file_lock(lock, status, wait=.true.)
        if (.not. status%ok()) call stop_with(status%message)
        call say('fo: testing ' // commit(:8) // ' before the push')
        call place(folder, commit)
        call program_own(own, status)
        job%program = own
        call words('test --quiet --locked', job%arguments)
        call folder_open(job%folder, folder // '/tree', status)
        allocate (job%environment)
        call environment_copy(job%environment)
        call environment_set(job%environment, 'GIT_DIR')
        call environment_set(job%environment, 'GIT_WORK_TREE')
        call environment_set(job%environment, 'GIT_INDEX_FILE')
        call environment_set(job%environment, 'GIT_PREFIX')
        call environment_set(job%environment, 'FO_INSIDE')
        call program_run(job, result, status)
        if (.not. status%ok()) call stop_with(status%message)
        if (result%exit_code /= 0) call stop_with('not pushed. Without this check: git push --no-verify', 1)
        call store_note(hex, '')
        call folder_close(job%folder, status)
    end subroutine check_commit

    subroutine place(folder, commit)
        !! Only files that differ from the commit before are written.
        character(len=*), intent(in) :: folder, commit
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        character(len=:), allocatable :: error, output
        job%program = 'git'
        call job%arguments%push('--work-tree=' // folder // '/tree')
        call words('read-tree --reset -u ' // commit, job%arguments)
        allocate (job%environment)
        call environment_copy(job%environment)
        call environment_set(job%environment, 'GIT_INDEX_FILE', folder // '/index')
        call program_run(job, result, status, output=output, error=error)
        if (.not. status%ok()) call stop_with(status%message)
        if (result%exit_code /= 0) call stop_with(error)
    end subroutine place

end module fo_push
