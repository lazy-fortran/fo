module fo_process
    use, intrinsic :: iso_fortran_env, only: int64, output_unit
    use, intrinsic :: iso_c_binding, only: c_null_char
    use fo_command, only: command_heartbeats, command_run, command_t, outcome_t, &
        TIMEOUT_NONE => LIMIT_NONE, TIMEOUT_CPU => LIMIT_CPU, TIMEOUT_WALL => LIMIT_WALL, &
        TIMEOUT_UNMEASURED => LIMIT_UNMEASURED, TIMEOUT_MEMORY => LIMIT_MEMORY
    use fo_job, only: job_start, process_poll_pid => job_poll, process_cancel_pid => job_cancel
    use fortstd_program, only: job_t, program_arguments, program_replace
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_info, file_info_t, file_is_program, folder_exists, link_read, name_resolve, program_own, &
        system_cores, system_is_terminal, system_memory_free, system_name, system_process_id, &
        system_set_variable
    implicit none
    private
    public :: process_detect_nproc, process_configure_openmp, process_configure_pkg_config
    public :: process_enter_toolchain, process_restore_toolchain
    public :: process_setenv_default, process_export_self_driver, process_self_executable
    public :: process_self_image_remember, process_self_image_replaced, process_self_reexec
    public :: process_start_argv_logged
    public :: process_last_run_meter
    public :: process_poll_pid, process_cancel_pid
    public :: process_run_logged
    public :: process_stderr_is_tty, process_write_stderr
    public :: process_getpid, process_getcwd, process_exit
    public :: process_suppress_heartbeats
    public :: process_run_argv_logged, argv_push, argv_push_split
    public :: argv_push_split_nl
    public :: TIMEOUT_NONE, TIMEOUT_CPU, TIMEOUT_WALL, TIMEOUT_UNMEASURED
    public :: TIMEOUT_MEMORY, process_set_memory_limit, process_memory_available_kb
    integer, parameter :: C_PATH_LEN = 4096
    integer, parameter :: C_ARG_LEN = 4096

    character(len=:), allocatable :: callers_compiler_path

    character(len=:), allocatable, save :: own_image
    type(file_info_t), save :: own_state

    !! Tests run on several threads, and each reads back its own run.
    integer(int64), save :: next_memory_limit = 0, last_peak_kb = -1, last_written = -1
    !$omp threadprivate(next_memory_limit, last_peak_kb, last_written)

contains

    subroutine process_setenv_default(name, value)
        character(len=*), intent(in) :: name, value
        type(status_t) :: status
        integer :: found

        call get_environment_variable(trim(name), status=found)
        if (found == 1) call system_set_variable(trim(name), trim(value), status)
    end subroutine process_setenv_default

    subroutine process_export_self_driver()
        !! Tests started by this fo use it, not another one in PATH.
        character(len=:), allocatable :: path
        type(status_t) :: status

        call program_own(path, status)
        if (.not. status%ok()) return
        call process_setenv_default('FO', path)
        call process_setenv_default('FO_BIN', path)
    end subroutine process_export_self_driver

    subroutine process_configure_openmp()
        !! Waiting threads of OpenMP would keep the processors busy that the
        !! compilers need. Programs of `fo exec` do not get this setting.
        call use_selected_toolchain()
        call process_setenv_default('OMP_WAIT_POLICY', 'PASSIVE')
    end subroutine process_configure_openmp

    subroutine process_enter_toolchain()
        !! The build of `fo exec` has the variables of `fo build`, since they
        !! are part of the cache keys. Its program gets back those of the caller.
        callers_compiler_path = variable('COMPILER_PATH')
        call use_selected_toolchain()
    end subroutine process_enter_toolchain

    subroutine process_restore_toolchain()
        type(status_t) :: status

        if (system_name() /= 'macos' .or. .not. allocated(callers_compiler_path)) return
        if (callers_compiler_path == '') then
            call system_set_variable('COMPILER_PATH', status=status)
        else
            call system_set_variable('COMPILER_PATH', callers_compiler_path, status)
        end if
    end subroutine process_restore_toolchain

    subroutine use_selected_toolchain()
        !! On macOS /usr/bin/as and /usr/bin/ld look for the toolchain in every
        !! call, a fifth of the time of a build of 200 sources. GCC looks into
        !! COMPILER_PATH first. PATH stays, since the folder also has a `cc`
        !! without the SDK and an `ar` that would hide those of the user.
        character(len=:), allocatable :: developer, folder, path
        character(len=*), parameter :: PLACES(2) = [character(len=46) :: &
            '/Toolchains/XcodeDefault.xctoolchain/usr/bin', '/usr/bin']
        type(status_t) :: status
        integer :: k

        if (system_name() /= 'macos') return
        developer = variable('DEVELOPER_DIR')
        if (developer == '') then
            call link_read('/var/db/xcode_select_link', developer, status)
            if (.not. status%ok()) return
        end if
        path = variable('COMPILER_PATH')
        do k = 1, size(PLACES)
            folder = developer//trim(PLACES(k))
            if (.not. file_is_program(folder//'/as')) cycle
            if (index(path, folder) == 1) return
            if (path /= '') folder = folder//':'//path
            call system_set_variable('COMPILER_PATH', folder, status)
            return
        end do
    end subroutine use_selected_toolchain

    subroutine process_configure_pkg_config()
        !! Homebrew keeps OpenBLAS and LAPACK out of the folders that pkg-config
        !! searches. They come after those of the user.
        character(len=*), parameter :: PREFIXES(3) = [character(len=26) :: '/opt/homebrew', &
            '/usr/local', '/home/linuxbrew/.linuxbrew']
        character(len=:), allocatable :: before, path
        type(status_t) :: status
        integer :: k

        if (system_name() == 'windows') return
        before = variable('PKG_CONFIG_PATH')
        path = before
        call add(variable('HOMEBREW_PREFIX'))
        do k = 1, size(PREFIXES)
            call add(trim(PREFIXES(k)))
        end do
        if (path /= before) call system_set_variable('PKG_CONFIG_PATH', path, status)
    contains
        subroutine add(prefix)
            character(len=*), intent(in) :: prefix
            character(len=*), parameter :: PACKAGES(2) = ['openblas', 'lapack  ']
            character(len=:), allocatable :: folder
            integer :: i

            if (prefix == '') return
            do i = 1, size(PACKAGES)
                folder = prefix//'/opt/'//trim(PACKAGES(i))//'/lib/pkgconfig'
                if (.not. folder_exists(folder)) cycle
                if (index(':'//path//':', ':'//folder//':') > 0) cycle
                if (path /= '') path = path//':'
                path = path//folder
            end do
        end subroutine add
    end subroutine process_configure_pkg_config

    function variable(name) result(value)
        !! Empty if it is not set.
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: value
        integer :: n

        call get_environment_variable(name, length=n)
        allocate (character(len=n) :: value)
        if (n > 0) call get_environment_variable(name, value)
    end function variable

    subroutine process_self_executable(path, found)
        !! Path of this running executable (the OS image, not argv[0]).
        character(len=*), intent(out) :: path
        logical, intent(out) :: found
        character(len=:), allocatable :: whole
        type(status_t) :: status

        call program_own(whole, status)
        path = whole
        found = status%ok() .and. len(whole) <= len(path)
    end subroutine process_self_executable

    subroutine process_self_image_remember()
        !! Has to come before fo can be reinstalled.
        type(status_t) :: status

        call program_own(own_image, status)
        if (status%ok()) call file_info(own_image, own_state, status)
        if (.not. status%ok()) own_image = ''
    end subroutine process_self_image_remember

    logical function process_self_image_replaced() result(replaced)
        !! A different fo executable now sits at the remembered path: fo was
        !! reinstalled while it ran.
        type(file_info_t) :: now
        type(status_t) :: status

        replaced = .false.
        if (.not. allocated(own_image)) return
        if (own_image == '') return
        call file_info(own_image, now, status)
        if (.not. status%ok()) return
        replaced = (now%device /= own_state%device .or. now%id /= own_state%id) .and. &
            file_is_program(own_image)
    end function process_self_image_replaced

    subroutine process_self_reexec(ierr)
        !! Become the executable at the remembered path, with the same
        !! arguments and streams. Returns only on failure.
        integer, intent(out) :: ierr
        type(job_t) :: job
        type(status_t) :: status

        flush (output_unit)
        job%program = own_image
        call program_arguments(job%arguments)
        call program_replace(job, status)
        ierr = 1
    end subroutine process_self_reexec

    subroutine process_suppress_heartbeats(suppress)
        logical, intent(in) :: suppress

        call command_heartbeats(.not. suppress)
    end subroutine process_suppress_heartbeats

    integer function process_getpid()
        !! Current process id. Used to make per-process unique paths so parallel
        !! test processes do not collide on shared /tmp names.
        process_getpid = system_process_id()
    end function process_getpid

    subroutine process_getcwd(path, exitcode)
        character(len=*), intent(out) :: path
        integer, intent(out) :: exitcode
        character(len=:), allocatable :: whole
        type(status_t) :: status

        call name_resolve('.', whole, status)
        path = whole
        exitcode = status%code
    end subroutine process_getcwd

    logical function process_stderr_is_tty()
        !! Whether progress can use an animated bar instead of plain lines.
        process_stderr_is_tty = system_is_terminal(2)
    end function process_stderr_is_tty

    subroutine process_exit(code)
        !! End the program with exit status code, after flushing standard
        !! output and error, without the "Error termination" banner and
        !! backtrace of ERROR STOP (which also printed before still-buffered
        !! messages when stderr is not a terminal).
        use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
        use fortsched_tiered_store, only: tiered_flush
        use fo_stat_memo, only: memo_save
        integer, intent(in) :: code

        ! File hashes observed in this run serve the next one; results this
        ! command proved reusable go to the disk tier in one batch.
        call memo_save()
        call tiered_flush()
        flush (output_unit)
        flush (error_unit)
        stop code, quiet = .true.
    end subroutine process_exit

    subroutine process_write_stderr(s)
        !! Exactly s, at once and without a new line.
        use, intrinsic :: iso_fortran_env, only: error_unit
        character(len=*), intent(in) :: s
        integer :: ios

        write (error_unit, '(a)', advance='no', iostat=ios) s
        flush (error_unit, iostat=ios)
    end subroutine process_write_stderr

    recursive subroutine process_run_argv_logged(cwd, packed, n_args, log_file, append, &
            timeout_s, exitcode, env_extra, heartbeat_s, cpu_budget_s, &
            timeout_kind, cpu_seconds, wall_seconds, slow_period_s, slow_label)
        !! Run a command given as an argv vector with no shell. packed holds
        !! n_args NUL-terminated tokens back-to-back (built by argv_begin/
        !! argv_push).
        !! With cpu_budget_s, timeout_s is a wall-clock safety cap and the child
        !! is killed early only once it has used cpu_budget_s of CPU time and
        !! been running that long; timeout_kind then reports which limit fired
        !! (see TIMEOUT_* parameters) and cpu_seconds is negative if unknown.
        character(len=*), intent(in) :: cwd, packed, log_file
        integer, intent(in) :: n_args
        logical, intent(in) :: append
        integer, intent(in) :: timeout_s
        integer, intent(out) :: exitcode
        character(len=*), intent(in), optional :: env_extra
        integer, intent(in), optional :: heartbeat_s
        integer, intent(in), optional :: cpu_budget_s
        integer, intent(out), optional :: timeout_kind
        real, intent(out), optional :: cpu_seconds, wall_seconds
        !! With cpu_budget_s: a "fo: SLOW <label> running for Ns" line every
        !! slow_period_s seconds (instead of the heartbeat).
        integer, intent(in), optional :: slow_period_s
        character(len=*), intent(in), optional :: slow_label
        type(command_t) :: command
        type(outcome_t) :: outcome

        call split_words(packed, n_args, command%words)
        command%folder = trim(cwd)
        command%log = trim(log_file)
        command%append = append
        command%wall_limit = timeout_s
        if (present(env_extra)) command%environment = trim(env_extra)
        if (present(heartbeat_s)) command%heartbeat = heartbeat_s
        if (present(cpu_budget_s)) then
            command%is_measured = .true.
            command%cpu_limit = cpu_budget_s
            command%memory_limit = next_memory_limit
            if (present(slow_period_s) .and. present(slow_label)) then
                command%heartbeat = slow_period_s
                command%label = trim(slow_label)
            end if
        end if
        call command_run(command, outcome)
        exitcode = outcome%exit_code
        if (present(cpu_budget_s)) then
            last_peak_kb = outcome%peak_kb
            last_written = outcome%written
        end if
        if (present(timeout_kind)) timeout_kind = outcome%limit
        if (present(cpu_seconds)) cpu_seconds = real(outcome%cpu_ms)/1000.0
        if (present(wall_seconds)) wall_seconds = real(outcome%wall_ms)/1000.0
    end subroutine process_run_argv_logged

    recursive subroutine split_words(packed, n, words)
        character(len=*), intent(in) :: packed
        integer, intent(in) :: n
        type(string_list_t), intent(out) :: words
        integer :: k, first, length

        first = 1
        do k = 1, n
            length = index(packed(first:), c_null_char) - 1
            if (length < 0) exit
            call words%push(packed(first:first + length - 1))
            first = first + length + 1
        end do
    end subroutine split_words

    integer(int64) function process_memory_available_kb() result(kb)
        !! Memory the system can give to new work (kB), 0 where unknown.
        kb = system_memory_free()/1024
    end function process_memory_available_kb

    subroutine process_set_memory_limit(limit_kb)
        !! Memory limit (kB of summed peak resident memory of the process
        !! tree, 0 = none) of the next budgeted run on this thread.
        integer(int64), intent(in) :: limit_kb

        next_memory_limit = max(0_int64, limit_kb)
    end subroutine process_set_memory_limit

    subroutine process_last_run_meter(peak_rss_kb, write_bytes)
        !! Peak resident memory (kB) and bytes written to storage of the last
        !! budgeted run on this thread; -1 where unknown (#364).
        integer(int64), intent(out) :: peak_rss_kb, write_bytes

        peak_rss_kb = last_peak_kb
        write_bytes = last_written
    end subroutine process_last_run_meter

    recursive subroutine argv_push(packed, n_args, token)
        !! Append one argv token (a whole word) to the packed NUL-separated
        !! buffer and bump the count. Empty tokens are skipped.
        character(len=:), allocatable, intent(inout) :: packed
        integer, intent(inout) :: n_args
        character(len=*), intent(in) :: token
        integer :: token_len
        integer :: used

        if (len_trim(token) == 0) return
        token_len = len_trim(token)
        used = 0
        if (allocated(packed)) used = len_trim(packed)
        call argv_reserve(packed, used + token_len + 1)
        packed(used + 1:used + token_len) = token(1:token_len)
        packed(used + token_len + 1:used + token_len + 1) = c_null_char
        n_args = n_args + 1
    end subroutine argv_push

    recursive subroutine argv_reserve(packed, required)
        character(len=:), allocatable, intent(inout) :: packed
        integer, intent(in) :: required
        character(len=:), allocatable :: grown
        integer :: old_len
        integer :: used
        integer :: new_len

        if (allocated(packed)) then
            old_len = len(packed)
            used = len_trim(packed)
        else
            old_len = 0
            used = 0
        end if
        if (old_len >= required) return
        new_len = max(64, old_len)
        do while (new_len < required)
            new_len = new_len * 2
        end do
        allocate (character(len=new_len) :: grown)
        grown(:) = ' '
        if (used > 0) grown(1:used) = packed(1:used)
        call move_alloc(grown, packed)
    end subroutine argv_reserve

    recursive subroutine argv_push_split(packed, n_args, words)
        !! Split words on spaces and append each non-empty field as its own
        !! argv token. Use for flag strings that hold several flags at once.
        character(len=:), allocatable, intent(inout) :: packed
        integer, intent(inout) :: n_args
        character(len=*), intent(in) :: words
        integer :: i, start, n

        n = len(words)
        start = 0
        do i = 1, n
            if (words(i:i) == ' ') then
                if (start > 0) then
                    call argv_push(packed, n_args, words(start:i - 1))
                    start = 0
                end if
            else if (start == 0) then
                start = i
            end if
        end do
        if (start > 0) call argv_push(packed, n_args, words(start:n))
    end subroutine argv_push_split

    recursive subroutine argv_push_split_nl(packed, n_args, words)
        !! Split words on newlines and append each non-empty line as one argv
        !! token, internal spaces preserved. Use for paths that may contain
        !! spaces (compiler -I/-J dirs, resolved library paths).
        character(len=:), allocatable, intent(inout) :: packed
        integer, intent(inout) :: n_args
        character(len=*), intent(in) :: words
        integer :: i, start, n

        n = len(words)
        start = 0
        do i = 1, n
            if (words(i:i) == char(10)) then
                if (start > 0) then
                    call argv_push(packed, n_args, words(start:i - 1))
                    start = 0
                end if
            else if (start == 0) then
                start = i
            end if
        end do
        if (start > 0) call argv_push(packed, n_args, words(start:n))
    end subroutine argv_push_split_nl

    integer function process_detect_nproc()
        process_detect_nproc = system_cores()
    end function process_detect_nproc

    subroutine process_start_argv_logged(cwd, packed_args, n_args, log_file, &
            pid, exitcode, env_extra, stays)
        !! Start a quote-proof argv command that runs while fo goes on.
        !! packed_args uses the NUL-separated representation built by argv_push.
        !! Optional env_extra assignments override the inherited environment.
        !! The command ends with fo, unless it stays.
        character(len=*), intent(in) :: cwd, packed_args, log_file
        integer, intent(in) :: n_args
        integer, intent(out) :: pid, exitcode
        character(len=*), intent(in), optional :: env_extra
        logical, intent(in), optional :: stays
        type(command_t) :: command

        call split_words(packed_args, n_args, command%words)
        command%folder = trim(cwd)
        command%log = trim(log_file)
        if (present(env_extra)) command%environment = trim(env_extra)
        call job_start(command, pid, exitcode, stays)
    end subroutine process_start_argv_logged

    subroutine process_run_logged(cwd, exe_path, log_file, append, timeout_s, &
            exitcode, cache_dir)
        character(len=*), intent(in) :: cwd, exe_path, log_file
        logical, intent(in) :: append
        integer, intent(in) :: timeout_s
        integer, intent(out) :: exitcode
        ! Optional: run the child with FO_CACHE_DIR set to this directory, so a
        ! test built in parallel uses its own cache and cannot corrupt a shared
        ! one.
        character(len=*), intent(in), optional :: cache_dir

        type(command_t) :: command
        type(outcome_t) :: outcome

        call command%words%push(trim(exe_path))
        command%folder = trim(cwd)
        command%log = trim(log_file)
        command%append = append
        command%wall_limit = timeout_s
        if (present(cache_dir)) then
            if (cache_dir /= '') command%environment = 'FO_CACHE_DIR='//trim(cache_dir)
        end if
        call command_run(command, outcome)
        exitcode = outcome%exit_code
    end subroutine process_run_logged

end module fo_process
