module fo_update
    !! Raises the commits of dependencies in fpm.toml to the newest ones.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_build, only: OUT, run_begin, run_t, run_take
    use fo_fetch, only: forget_heads, git
    use fo_text, only: environment, say, stop_with, words
    use fo_toml, only: toml_read, toml_t
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, queue_close, queue_open, queue_t
    use fortstd_status, only: status_t
    use fortstd_string, only: replace_all, string_list_t
    use fortstd_system, only: file_info, file_info_t, file_read_all, file_write_all, folder_create, time_now
    implicit none
    private
    integer(int64), parameter :: MINUTE = 60000000000_int64

    public :: pins_raise, pins_follow, pins_restore

contains

    subroutine pins_follow(old)
        !! For a project with `raise-pins = true`: asks once in 30 minutes. `old` is
        !! the text of fpm.toml before, empty if nothing was newer.
        character(len=:), allocatable, intent(out) :: old
        type(file_info_t) :: info
        type(status_t) :: status
        old = ''
        if (environment('FO_LOCKED') == '1' .or. environment('FO_INSIDE') == '1') return
        call file_info(OUT // 'asked', info, status)
        if (status%ok() .and. time_now() - info%modified < 30*MINUTE) return
        call folder_create(OUT, status, parents=.true.)
        call file_write_all(OUT // 'asked', '', status)
        call pins_raise(.true., old)
    end subroutine pins_follow

    subroutine pins_restore(old)
        character(len=*), intent(in) :: old
        type(status_t) :: status
        call file_write_all('fpm.toml', old, status)
        if (.not. status%ok()) call stop_with(status%message)
    end subroutine pins_restore

    subroutine pins_raise(own_only, old)
        !! `own_only`: only repositories of the owner of this one.
        logical, intent(in) :: own_only
        character(len=:), allocatable, intent(out) :: old
        type(toml_t) :: t
        type(string_list_t) :: urls, pins, names, tables
        type(run_t), allocatable :: runs(:)
        type(queue_t) :: queue
        type(job_t) :: job, empty
        type(program_result_t) :: result
        type(status_t) :: status
        character(len=:), allocatable :: text, error, url, pin, owner, before
        logical :: ok
        integer :: k, node, slot, n
        old = ''
        call file_read_all('fpm.toml', text, status)
        if (.not. status%ok()) call stop_with('no fpm.toml')
        before = text
        call toml_read(text, t, error)
        if (len(error) > 0) call stop_with('fpm.toml:' // error)
        owner = ''
        if (own_only) then
            call git('', 'config remote.origin.url', url, ok)
            if (.not. ok) return
            owner = owner_of(url(:len(url) - 1))
        end if
        call words('dependencies dev-dependencies', tables)
        do k = 1, tables%n
            node = t%first(t%at(1, tables%items(k)%s))
            do while (node > 0)
                url = ''
                pin = ''
                call t%text(node, 'git', url)
                call t%text(node, 'rev', pin)
                ok = len(url) > 0 .and. len(pin) >= 7
                if (ok .and. own_only) ok = owner_of(url) == owner
                if (ok .and. .not. urls%has(url)) then
                    call urls%push(url)
                    call pins%push(pin)
                    call names%push(t%key(node))
                end if
                node = t%next(node)
            end do
        end do
        if (.not. own_only) call forget_heads()
        if (urls%n == 0) return
        ! all servers at the same time
        allocate (runs(urls%n))
        call queue_open(queue, status)
        if (.not. status%ok()) call stop_with(status%message)
        do k = 1, urls%n
            job = empty
            job%program = 'git'
            call words('ls-remote ' // urls%items(k)%s // ' HEAD', job%arguments)
            allocate (job%environment)
            call environment_copy(job%environment)
            call environment_set(job%environment, 'GIT_TERMINAL_PROMPT', '0')
            call run_begin(runs(k), job, k, k, queue)
        end do
        n = urls%n
        do while (n > 0)
            call run_take(runs, queue, slot, result, limit=20000000000_int64)
            if (slot == 0) exit             ! a server does not answer, so its pin stays
            n = n - 1
            if (result%exit_code /= 0 .or. runs(slot)%n < 40) cycle
            pin = runs(slot)%text(:40)
            if (verify(pin, '0123456789abcdef') > 0) cycle
            if (index(pin, pins%items(slot)%s) == 1) cycle
            text = replace_all(text, pins%items(slot)%s, pin)
            call say('fo: ' // names%items(slot)%s // ' ' // pins%items(slot)%s(:7) // ' -> ' // pin(:7))
        end do
        call queue_close(queue, status)
        if (text == before) return
        call file_write_all('fpm.toml', text, status)
        if (.not. status%ok()) call stop_with(status%message)
        old = before
    end subroutine pins_raise

    function owner_of(url) result(owner)
        !! host/owner of https://host/owner/name and git@host:owner/name.
        character(len=*), intent(in) :: url
        character(len=:), allocatable :: owner
        owner = url
        if (index(owner, '://') > 0) owner = owner(index(owner, '://') + 3:)
        if (index(owner, '@') > 0) owner = owner(index(owner, '@') + 1:)
        if (index(owner, ':') > 0) owner(index(owner, ':'):index(owner, ':')) = '/'
        owner = owner(:max(0, index(owner, '/', back=.true.) - 1))
    end function owner_of

end module fo_update
