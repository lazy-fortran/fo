module fo_process
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char, &
        c_ptr, c_null_ptr
    implicit none
    private
    public :: process_detect_nproc, process_configure_openmp, process_configure_pkg_config
    public :: process_enter_toolchain, process_restore_toolchain
    public :: process_setenv_default, process_export_self_driver, process_self_executable
    public :: process_self_image_replaced, process_self_reexec
    public :: process_scan_sources
    public :: process_has_fortran_source_ext
    public :: process_start_argv_logged
    public :: process_last_run_meter
    public :: process_set_async_scope, process_reap_adopted_scope_zombies
    public :: process_scope_t, process_scope_begin, process_scope_end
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
    !! Which limit killed a budgeted child (process_run_argv_logged).
    integer, parameter :: TIMEOUT_NONE = 0, TIMEOUT_CPU = 1, TIMEOUT_WALL = 2
    integer, parameter :: TIMEOUT_UNMEASURED = 3
    !! The test's process tree exceeded its memory limit (#364).
    integer, parameter :: TIMEOUT_MEMORY = 4

    type :: process_scope_t
        private
        type(c_ptr) :: previous = c_null_ptr
    end type process_scope_t

    interface
        function fo_c_process_push_async_scope(state_dir, previous) &
                bind(C, name='fo_c_process_push_async_scope') result(ierr)
            import :: c_char, c_int, c_ptr
            character(kind=c_char), intent(in) :: state_dir(*)
            type(c_ptr), intent(inout) :: previous
            integer(c_int) :: ierr
        end function fo_c_process_push_async_scope

        function fo_c_process_pop_async_scope(previous) &
                bind(C, name='fo_c_process_pop_async_scope') result(ierr)
            import :: c_int, c_ptr
            type(c_ptr), intent(inout) :: previous
            integer(c_int) :: ierr
        end function fo_c_process_pop_async_scope

        function fo_c_process_set_async_scope(state_dir, owner_pid, owner_start) &
                bind(C, name='fo_c_process_set_async_scope') result(ierr)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: state_dir(*), owner_start(*)
            integer(c_int), value :: owner_pid
            integer(c_int) :: ierr
        end function fo_c_process_set_async_scope

        function fo_c_reap_adopted_scope_zombies() &
                bind(C, name='fo_c_reap_adopted_scope_zombies') result(ierr)
            import :: c_int
            integer(c_int) :: ierr
        end function fo_c_reap_adopted_scope_zombies

        subroutine fo_c_detect_nproc(nproc) bind(C, name='fo_c_detect_nproc')
            import :: c_int
            integer(c_int), intent(out) :: nproc
        end subroutine fo_c_detect_nproc

        subroutine fo_c_configure_openmp() bind(C, name='fo_c_configure_openmp')
        end subroutine fo_c_configure_openmp

        subroutine process_enter_toolchain() bind(C, name='fo_c_enter_toolchain')
        end subroutine process_enter_toolchain

        subroutine process_restore_toolchain() bind(C, name='fo_c_restore_toolchain')
        end subroutine process_restore_toolchain

        subroutine fo_c_configure_pkg_config() bind(C, name='fo_c_configure_pkg_config')
        end subroutine fo_c_configure_pkg_config

        subroutine fo_c_setenv_default(name, value) &
                bind(C, name='fo_c_setenv_default')
            import :: c_char
            character(kind=c_char), intent(in) :: name(*)
            character(kind=c_char), intent(in) :: value(*)
        end subroutine fo_c_setenv_default

        integer(c_int) function fo_c_self_executable(path, capacity) &
                bind(C, name='fo_c_self_executable')
            import :: c_char, c_int
            character(kind=c_char), intent(out) :: path(*)
            integer(c_int), value :: capacity
        end function fo_c_self_executable

        integer(c_int) function fo_c_self_image_replaced() &
                bind(C, name='fo_c_self_image_replaced')
            import :: c_int
        end function fo_c_self_image_replaced

        integer(c_int) function fo_c_self_reexec() bind(C, name='fo_c_self_reexec')
            import :: c_int
        end function fo_c_self_reexec

        subroutine fo_c_suppress_heartbeats(suppress) &
                bind(C, name='fo_c_suppress_heartbeats')
            import :: c_int
            integer(c_int), value :: suppress
        end subroutine fo_c_suppress_heartbeats

        function fo_c_isatty(fd) bind(C, name='fo_c_isatty') result(r)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: r
        end function fo_c_isatty

        subroutine fo_c_getpid(pid_out) bind(C, name='fo_c_getpid')
            import :: c_int
            integer(c_int), intent(out) :: pid_out
        end subroutine fo_c_getpid

        subroutine fo_c_getcwd(path, path_len, exitcode) bind(C, name='fo_c_getcwd')
            import :: c_char, c_int
            character(kind=c_char), intent(out) :: path(*)
            integer(c_int), value :: path_len
            integer(c_int), intent(out) :: exitcode
        end subroutine fo_c_getcwd

        subroutine fo_c_write_stderr(buf, n) bind(C, name='fo_c_write_stderr')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: buf(*)
            integer(c_int), value :: n
        end subroutine fo_c_write_stderr

        subroutine fo_c_scan_sources(root, output_file, exitcode) &
                bind(C, name='fo_c_scan_sources')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: root(*), output_file(*)
            integer(c_int), intent(out) :: exitcode
        end subroutine fo_c_scan_sources

        function fo_c_has_fortran_source_ext(path) &
                bind(C, name='fo_c_has_fortran_source_ext') result(yes)
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: yes
        end function fo_c_has_fortran_source_ext

        subroutine fo_c_start_argv_logged(cwd, args, args_len, n_args, &
                log_file, env_extra, pid, exitcode) &
                bind(C, name='fo_c_start_argv_logged')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: cwd(*), args(*), log_file(*)
            character(kind=c_char), intent(in) :: env_extra(*)
            integer(c_int), value :: args_len, n_args
            integer(c_int), intent(out) :: pid, exitcode
        end subroutine fo_c_start_argv_logged

        subroutine fo_c_run_logged(cwd, exe_path, log_file, append, timeout_s, &
                env_extra, exitcode) bind(C, name='fo_c_run_logged')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: cwd(*), exe_path(*), log_file(*)
            character(kind=c_char), intent(in) :: env_extra(*)
            integer(c_int), value :: append, timeout_s
            integer(c_int), intent(out) :: exitcode
        end subroutine fo_c_run_logged

        subroutine fo_c_run_argv_logged(cwd, args, args_len, n_args, log_file, &
                append, timeout_s, heartbeat_s, env_extra, exitcode) &
                bind(C, name='fo_c_run_argv_logged')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: cwd(*), args(*), log_file(*)
            character(kind=c_char), intent(in) :: env_extra(*)
            integer(c_int), value :: args_len, n_args, append, timeout_s
            integer(c_int), value :: heartbeat_s
            integer(c_int), intent(out) :: exitcode
        end subroutine fo_c_run_argv_logged

        subroutine fo_c_run_argv_budget(cwd, args, args_len, n_args, log_file, &
                append, cpu_budget_s, timeout_s, heartbeat_s, env_extra, &
                exitcode, timeout_kind, cpu_ms, wall_ms) &
                bind(C, name='fo_c_run_argv_budget')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: cwd(*), args(*), log_file(*)
            character(kind=c_char), intent(in) :: env_extra(*)
            integer(c_int), value :: args_len, n_args, append, cpu_budget_s
            integer(c_int), value :: timeout_s, heartbeat_s
            integer(c_int), intent(out) :: exitcode, timeout_kind
            integer(c_long_long), intent(out) :: cpu_ms, wall_ms
        end subroutine fo_c_run_argv_budget

        subroutine fo_c_run_argv_slow(cwd, args, args_len, n_args, log_file, &
                append, cpu_budget_s, timeout_s, slow_period_s, slow_label, &
                env_extra, exitcode, timeout_kind, cpu_ms, wall_ms) &
                bind(C, name='fo_c_run_argv_slow')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: cwd(*), args(*), log_file(*)
            character(kind=c_char), intent(in) :: slow_label(*), env_extra(*)
            integer(c_int), value :: args_len, n_args, append, cpu_budget_s
            integer(c_int), value :: timeout_s, slow_period_s
            integer(c_int), intent(out) :: exitcode, timeout_kind
            integer(c_long_long), intent(out) :: cpu_ms, wall_ms
        end subroutine fo_c_run_argv_slow

        subroutine fo_c_last_run_meter(peak_rss_kb, write_bytes) &
                bind(C, name='fo_c_last_run_meter')
            import :: c_long_long
            integer(c_long_long), intent(out) :: peak_rss_kb, write_bytes
        end subroutine fo_c_last_run_meter

        subroutine fo_c_set_memory_limit(limit_kb) bind(C, name='fo_c_set_memory_limit')
            import :: c_long_long
            integer(c_long_long), value :: limit_kb
        end subroutine fo_c_set_memory_limit

        function fo_c_memory_available_kb() result(kb) &
                bind(C, name='fo_c_memory_available_kb')
            import :: c_long_long
            integer(c_long_long) :: kb
        end function fo_c_memory_available_kb

        subroutine fo_c_exit(code) bind(C, name='fo_c_exit')
            import :: c_int
            integer(c_int), value :: code
        end subroutine fo_c_exit

        subroutine fo_c_poll_pid(pid, done, exitcode) &
                bind(C, name='fo_c_poll_pid')
            import :: c_int
            integer(c_int), value :: pid
            integer(c_int), intent(out) :: done, exitcode
        end subroutine fo_c_poll_pid

        subroutine fo_c_cancel_pid(pid, exitcode) bind(C, name='fo_c_cancel_pid')
            import :: c_int
            integer(c_int), value :: pid
            integer(c_int), intent(out) :: exitcode
        end subroutine fo_c_cancel_pid

    end interface

contains

    subroutine process_scope_begin(state_dir, scope, exitcode)
        !! Claim exact current-process ownership while retaining the caller scope.
        character(len=*), intent(in) :: state_dir
        type(process_scope_t), intent(inout) :: scope
        integer, intent(out) :: exitcode
        exitcode = int(fo_c_process_push_async_scope( &
            trim(state_dir)//c_null_char, scope%previous))
    end subroutine process_scope_begin

    subroutine process_scope_end(scope, exitcode)
        type(process_scope_t), intent(inout) :: scope
        integer, intent(out) :: exitcode
        exitcode = int(fo_c_process_pop_async_scope(scope%previous))
    end subroutine process_scope_end

    subroutine process_set_async_scope(state_dir, owner_pid, owner_start, exitcode)
        !! Tie future async process launches in this owner to its durable state.
        character(len=*), intent(in) :: state_dir, owner_start
        integer, intent(in) :: owner_pid
        integer, intent(out) :: exitcode
        integer(c_int) :: c_exit

        c_exit = fo_c_process_set_async_scope(trim(state_dir)//c_null_char, &
            int(owner_pid, c_int), trim(owner_start)//c_null_char)
        exitcode = int(c_exit)
    end subroutine process_set_async_scope

    subroutine process_reap_adopted_scope_zombies(exitcode)
        !! Reap adopted dead children only in the exact registered scope owner.
        integer, intent(out) :: exitcode

        exitcode = int(fo_c_reap_adopted_scope_zombies())
    end subroutine process_reap_adopted_scope_zombies

    subroutine process_setenv_default(name, value)
        !! Put `name=value` in the environment unless the user already set it.
        character(len=*), intent(in) :: name, value

        call fo_c_setenv_default(trim(name)//c_null_char, trim(value)//c_null_char)
    end subroutine process_setenv_default

    subroutine process_self_executable(path, found)
        !! Path of this running executable (the OS image, not argv[0]).
        character(len=*), intent(out) :: path
        logical, intent(out) :: found
        character(kind=c_char) :: c_path(4097)
        integer :: i

        path = ''
        found = fo_c_self_executable(c_path, int(size(c_path), c_int)) == 0_c_int
        if (.not. found) return
        do i = 1, min(size(c_path) - 1, len(path))
            if (c_path(i) == c_null_char) exit
            path(i:i) = c_path(i)
        end do
    end subroutine process_self_executable

    logical function process_self_image_replaced() result(replaced)
        !! A different fo executable now sits at the path this process
        !! started from: fo was reinstalled while it ran.
        replaced = fo_c_self_image_replaced() /= 0_c_int
    end function process_self_image_replaced

    subroutine process_self_reexec(ierr)
        !! Become the executable at this process's start path, with the same
        !! arguments and open descriptors. Returns only on failure.
        use, intrinsic :: iso_fortran_env, only: output_unit
        integer, intent(out) :: ierr

        flush (output_unit)
        ierr = int(fo_c_self_reexec())
    end subroutine process_self_reexec

    subroutine process_export_self_driver()
        !! Default FO and FO_BIN to this running image for test children.
        character(len=4096) :: path
        logical :: found

        call process_self_executable(path, found)
        if (.not. found) return
        call process_setenv_default('FO', trim(path))
        call process_setenv_default('FO_BIN', trim(path))
    end subroutine process_export_self_driver

    subroutine process_configure_openmp()
        call fo_c_configure_openmp()
    end subroutine process_configure_openmp

    subroutine process_configure_pkg_config()
        call fo_c_configure_pkg_config()
    end subroutine process_configure_pkg_config

    subroutine process_suppress_heartbeats(suppress)
        logical, intent(in) :: suppress

        call fo_c_suppress_heartbeats(merge(1_c_int, 0_c_int, suppress))
    end subroutine process_suppress_heartbeats

    integer function process_getpid()
        !! Current process id. Used to make per-process unique paths so parallel
        !! test processes do not collide on shared /tmp names.
        integer(c_int) :: pid
        call fo_c_getpid(pid)
        process_getpid = int(pid)
    end function process_getpid

    subroutine process_getcwd(path, exitcode)
        character(len=*), intent(out) :: path
        integer, intent(out) :: exitcode

        character(kind=c_char) :: c_path(C_PATH_LEN)
        integer(c_int) :: c_exit
        integer :: i

        c_path = c_null_char
        call fo_c_getcwd(c_path, int(C_PATH_LEN, c_int), c_exit)
        path = ''
        exitcode = int(c_exit)
        if (exitcode /= 0) return
        do i = 1, min(len(path), C_PATH_LEN)
            if (c_path(i) == c_null_char) exit
            path(i:i) = char(iachar(c_path(i)))
        end do
    end subroutine process_getcwd

    logical function process_stderr_is_tty()
        !! True when stderr (fd 2) is a terminal, so progress can use an
        !! animated carriage-return bar instead of plain lines.
        process_stderr_is_tty = fo_c_isatty(2_c_int) /= 0
    end function process_stderr_is_tty

    subroutine process_exit(code)
        !! End the program with exit status code, after flushing standard
        !! output and error, without the "Error termination" banner and
        !! backtrace of ERROR STOP (which also printed before still-buffered
        !! messages when stderr is not a terminal).
        use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
        use fx_tiered_store, only: tiered_flush
        use fo_stat_memo, only: memo_save
        integer, intent(in) :: code

        ! File hashes observed in this run serve the next one; results this
        ! command proved reusable go to the disk tier in one batch.
        call memo_save()
        call tiered_flush()
        flush (output_unit)
        flush (error_unit)
        call fo_c_exit(int(code, c_int))
    end subroutine process_exit

    subroutine process_write_stderr(s)
        !! Raw unbuffered write of s to stderr (no newline added, no fork).
        character(len=*), intent(in) :: s
        if (len(s) > 0) call fo_c_write_stderr(s, int(len(s), c_int))
    end subroutine process_write_stderr

    recursive subroutine process_run_argv_logged(cwd, packed, n_args, log_file, append, &
            timeout_s, exitcode, env_extra, heartbeat_s, cpu_budget_s, &
            timeout_kind, cpu_seconds, wall_seconds, slow_period_s, slow_label)
        !! Run a command given as an argv vector with no shell. packed holds
        !! n_args NUL-terminated tokens back-to-back (built by argv_begin/
        !! argv_push). This is the quote-proof, async-signal-safe path for
        !! compile/link inside the OpenMP build loop: fork+execve, no /bin/sh.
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
        integer(c_int) :: ec, ap, heartbeat, kind
        integer(c_long_long) :: cpu_ms, wall_ms
        character(kind=c_char) :: c_env(C_PATH_LEN)
        logical :: has_env
        integer :: args_len

        ap = 0
        if (append) ap = 1
        heartbeat = -1_c_int
        if (present(heartbeat_s)) heartbeat = int(heartbeat_s, c_int)
        args_len = len_trim(packed)
        has_env = present(env_extra)
        if (has_env) has_env = len_trim(env_extra) > 0
        if (has_env) then
            call to_c_string(env_extra, c_env)
        else
            c_env(1) = c_null_char
        end if
        if (present(cpu_budget_s) .and. present(slow_period_s) .and. &
            present(slow_label)) then
            call fo_c_run_argv_slow(trim(cwd)//c_null_char, packed, &
                int(args_len, c_int), int(n_args, c_int), &
                trim(log_file)//c_null_char, ap, int(cpu_budget_s, c_int), &
                int(timeout_s, c_int), int(slow_period_s, c_int), &
                trim(slow_label)//c_null_char, c_env, ec, kind, cpu_ms, wall_ms)
        else if (present(cpu_budget_s)) then
            call fo_c_run_argv_budget(trim(cwd)//c_null_char, packed, &
                int(args_len, c_int), int(n_args, c_int), &
                trim(log_file)//c_null_char, ap, int(cpu_budget_s, c_int), &
                int(timeout_s, c_int), heartbeat, c_env, ec, kind, cpu_ms, &
                wall_ms)
        else
            call fo_c_run_argv_logged(trim(cwd)//c_null_char, packed, &
                int(args_len, c_int), int(n_args, c_int), &
                trim(log_file)//c_null_char, ap, &
                int(timeout_s, c_int), heartbeat, c_env, ec)
            kind = TIMEOUT_NONE
            cpu_ms = -1
            wall_ms = 0
        end if
        exitcode = int(ec)
        if (present(timeout_kind)) timeout_kind = int(kind)
        if (present(cpu_seconds)) cpu_seconds = real(cpu_ms) / 1000.0
        if (present(wall_seconds)) wall_seconds = real(wall_ms) / 1000.0
    end subroutine process_run_argv_logged

    integer(c_long_long) function process_memory_available_kb() result(kb)
        !! Memory the system can give to new work (kB), -1 where unknown.
        kb = fo_c_memory_available_kb()
    end function process_memory_available_kb

    subroutine process_set_memory_limit(limit_kb)
        !! Memory limit (kB of summed peak resident memory of the process
        !! tree, 0 = none) of the next budgeted run on this thread.
        integer(c_long_long), intent(in) :: limit_kb

        call fo_c_set_memory_limit(limit_kb)
    end subroutine process_set_memory_limit

    subroutine process_last_run_meter(peak_rss_kb, write_bytes)
        !! Peak resident memory (kB) and bytes written to storage of the last
        !! budgeted run on this thread; -1 where unknown (#364).
        integer(c_long_long), intent(out) :: peak_rss_kb, write_bytes

        call fo_c_last_run_meter(peak_rss_kb, write_bytes)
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

    function process_detect_nproc() result(nproc)
        integer :: nproc

        integer(c_int) :: c_nproc

        call fo_c_detect_nproc(c_nproc)
        nproc = int(c_nproc)
        if (nproc < 1) nproc = 1
    end function process_detect_nproc

    subroutine process_scan_sources(root, output_file, exitcode)
        character(len=*), intent(in) :: root, output_file
        integer, intent(out) :: exitcode

        character(kind=c_char) :: c_root(C_PATH_LEN), c_output(C_PATH_LEN)
        integer(c_int) :: c_exit

        call to_c_string(root, c_root)
        call to_c_string(output_file, c_output)
        call fo_c_scan_sources(c_root, c_output, c_exit)
        exitcode = int(c_exit)
    end subroutine process_scan_sources

    logical function process_has_fortran_source_ext(path) result(yes)
        character(len=*), intent(in) :: path
        character(kind=c_char, len=:), allocatable :: c_path

        c_path = trim(path)//c_null_char
        yes = fo_c_has_fortran_source_ext(c_path) /= 0_c_int
    end function process_has_fortran_source_ext

    subroutine process_start_argv_logged(cwd, packed_args, n_args, log_file, &
            pid, exitcode, env_extra)
        !! Start a quote-proof argv command in an owned process session.
        !! packed_args uses the NUL-separated representation built by argv_push.
        !! Optional env_extra assignments override the inherited environment.
        character(len=*), intent(in) :: cwd, packed_args, log_file
        integer, intent(in) :: n_args
        integer, intent(out) :: pid, exitcode
        character(len=*), intent(in), optional :: env_extra

        integer(c_int) :: c_pid, c_exit
        integer :: args_len
        character(kind=c_char) :: c_env(C_PATH_LEN)
        logical :: has_env

        args_len = len_trim(packed_args)
        has_env = present(env_extra)
        if (has_env) has_env = len_trim(env_extra) > 0
        if (has_env) then
            call to_c_string(env_extra, c_env)
        else
            c_env(1) = c_null_char
        end if
        call fo_c_start_argv_logged(trim(cwd)//c_null_char, packed_args, &
            int(args_len, c_int), int(n_args, c_int), &
            trim(log_file)//c_null_char, c_env, c_pid, c_exit)
        pid = int(c_pid)
        exitcode = int(c_exit)
    end subroutine process_start_argv_logged

    subroutine process_run_logged(cwd, exe_path, log_file, append, timeout_s, &
            exitcode, cache_dir)
        character(len=*), intent(in) :: cwd, exe_path, log_file
        logical, intent(in) :: append
        integer, intent(in) :: timeout_s
        integer, intent(out) :: exitcode
        ! Optional: run the child with FO_CACHE_DIR set to this directory, so a
        ! test built in parallel uses its own cache and cannot corrupt a shared
        ! one. The KEY=VALUE env is applied via execve (async-signal-safe).
        character(len=*), intent(in), optional :: cache_dir

        character(kind=c_char) :: c_cwd(C_PATH_LEN), c_exe(C_PATH_LEN)
        character(kind=c_char) :: c_log(C_PATH_LEN)
        character(kind=c_char) :: c_env(C_PATH_LEN)
        integer(c_int) :: c_exit, c_append
        logical :: sc_ok

        call to_c_string(cwd, c_cwd)
        call to_c_string(exe_path, c_exe)
        call to_c_string(log_file, c_log)
        sc_ok = present(cache_dir)
        if (sc_ok) sc_ok = (len_trim(cache_dir) > 0)
        if (sc_ok) then
            call to_c_string('FO_CACHE_DIR='//trim(cache_dir), c_env)
        else
            c_env(1) = c_null_char
        end if
        c_append = 0
        if (append) c_append = 1
        call fo_c_run_logged(c_cwd, c_exe, c_log, c_append, &
            int(timeout_s, c_int), c_env, c_exit)
        exitcode = int(c_exit)
    end subroutine process_run_logged

    subroutine process_poll_pid(pid, done, exitcode)
        integer, intent(in) :: pid
        logical, intent(out) :: done
        integer, intent(out) :: exitcode

        integer(c_int) :: c_done, c_exit

        call fo_c_poll_pid(int(pid, c_int), c_done, c_exit)
        done = c_done /= 0
        exitcode = int(c_exit)
    end subroutine process_poll_pid

    subroutine process_cancel_pid(pid, exitcode)
        !! Cancel only the registered session; stale or unknown pids return an error.
        integer, intent(in) :: pid
        integer, intent(out) :: exitcode

        integer(c_int) :: c_exit

        call fo_c_cancel_pid(int(pid, c_int), c_exit)
        exitcode = int(c_exit)
    end subroutine process_cancel_pid

    subroutine to_c_string(text, c_text)
        character(len=*), intent(in) :: text
        character(kind=c_char), intent(out) :: c_text(:)

        integer :: i, n

        c_text = c_null_char
        n = min(len_trim(text), size(c_text) - 1)
        do i = 1, n
            c_text(i) = char(iachar(text(i:i)), kind=c_char)
        end do
        c_text(n + 1) = c_null_char
    end subroutine to_c_string

end module fo_process
