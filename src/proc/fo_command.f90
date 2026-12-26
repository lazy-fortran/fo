module fo_command
    !! Runs a command and waits for its end, within limits of time and memory.
    !! No shell takes part. Everything the command started ends with it, and
    !! the command ends with fo.
    use, intrinsic :: iso_fortran_env, only: error_unit, int64
    use fortstd_program, only: environment_copy, environment_set, event_t, job_t, program_close, &
        program_result, program_result_t, program_start, program_stop, program_t, program_usage, &
        program_usage_t, queue_close, queue_open, queue_program, queue_t, queue_wait, stream_t, &
        EVENT_ENDED, STREAM_FILE, STREAM_NOTHING, STREAM_OUTPUT, STREAM_SAME
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_close, file_info, file_info_t, file_open, file_read_all, &
        file_write_at, folder_close, folder_open, link_read, time_steady, CREATE_OR_EMPTY, &
        CREATE_IF_MISSING, OPEN_WRITE
    implicit none
    private

    public :: command_run, command_heartbeats, command_prepare, command_report

    !! The limit that ended a command.
    integer, parameter, public :: LIMIT_NONE = 0, LIMIT_CPU = 1, LIMIT_WALL = 2, &
        LIMIT_UNMEASURED = 3, LIMIT_MEMORY = 4

    type, public :: command_t
        type(string_list_t) :: words            !! the program and its arguments
        character(len=:), allocatable :: folder !! to work in, or that of fo
        character(len=:), allocatable :: log    !! for output and errors, or those of fo
        character(len=:), allocatable :: environment    !! NAME=value;NAME=value to change
        character(len=:), allocatable :: label  !! of the progress line for a slow command
        logical :: append = .false.
        logical :: is_measured = .false.
        integer :: wall_limit = 0               !! seconds, 0 for none
        integer :: cpu_limit = 0                !! seconds of the program itself, 0 for none
        integer :: heartbeat = -1               !! seconds, 0 for none, -1 for the user's setting
        integer(int64) :: memory_limit = 0      !! kB of all its processes, 0 for none
    end type command_t

    type, public :: outcome_t
        integer :: exit_code = 0        !! 124 at a limit, 126 or 127 if it does not start
        integer :: limit = LIMIT_NONE
        integer(int64) :: cpu_ms = -1, wall_ms = 0, peak_kb = -1, written = -1
    end type outcome_t

    integer(int64), parameter :: SECOND = 1000000000_int64, MILLISECOND = 1000000_int64
    integer(int64), parameter :: NEVER = huge(0_int64)
    integer(int64), parameter :: CPU_STEP = 200*MILLISECOND, METER_STEP = 200*MILLISECOND

    logical, save :: is_quiet = .false.

contains

    subroutine command_heartbeats(wanted)
        logical, intent(in) :: wanted

        is_quiet = .not. wanted
    end subroutine command_heartbeats

    recursive subroutine command_run(command, outcome)
        type(command_t), intent(in) :: command
        type(outcome_t), intent(out) :: outcome
        type(job_t) :: job
        type(program_t) :: run
        type(queue_t) :: queue
        type(program_result_t) :: result
        type(status_t) :: status, other
        logical :: has_ended

        call command_prepare(command, job, status)
        if (status%ok()) call queue_open(queue, status)
        if (status%ok()) call program_start(run, job, status)
        if (.not. status%ok()) then
            outcome%exit_code = merge(127, 126, status%code == STD_ERR_NOT_FOUND)
            call command_report(job, 'fo: '//status%message)
        else
            call queue_program(queue, run, 1, status)
            call wait_within_limits(command, job, run, queue, outcome, has_ended)
            if (has_ended) then
                if (command%is_measured) call measure(run, outcome)
                call program_result(run, result, status)
                if (outcome%limit == LIMIT_NONE) then
                    outcome%exit_code = result%exit_code
                    if (.not. status%ok()) outcome%exit_code = 126
                    if (outcome%cpu_ms < 0) outcome%cpu_ms = result%cpu_time/MILLISECOND
                end if
                if (run%usage%peak_memory > 0) outcome%peak_kb = run%usage%peak_memory/1024
                call program_close(run, other)
            end if
            ! Nothing ends a process that a dead file system blocks. It is left.
        end if
        call queue_close(queue, other)
        call file_close(job%output%file, other)
        call folder_close(job%folder, other)
    end subroutine command_run

    recursive subroutine command_prepare(command, job, status)
        type(command_t), intent(in) :: command
        type(job_t), intent(out) :: job
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: log, folder
        integer :: k

        folder = ''
        if (allocated(command%folder)) folder = command%folder
        if (folder /= '') call folder_open(job%folder, folder, status)
        if (.not. status%ok()) return
        job%program = ''
        if (command%words%n > 0) job%program = command%words%items(1)%s
        ! As a shell would find it after the change to the folder.
        if (folder /= '' .and. index(job%program, '/') > 1) job%program = folder//'/'//job%program
        do k = 2, command%words%n
            call job%arguments%push(command%words%items(k)%s)
        end do
        if (allocated(command%environment)) then
            if (command%environment /= '') call change_environment(command%environment, job)
        end if
        job%input = stream_t(STREAM_SAME)
        log = ''
        if (allocated(command%log)) log = command%log
        if (log == '') return
        job%error%kind = STREAM_OUTPUT
        if (log == '/dev/null') then
            job%output%kind = STREAM_NOTHING
            return
        end if
        if (folder /= '' .and. scan(log, '/\') /= 1 .and. index(log, ':') /= 2) log = folder//'/'//log
        job%output = stream_t(STREAM_FILE, append=.true.)
        call file_open(job%output%file, log, OPEN_WRITE, status, &
            merge(CREATE_IF_MISSING, CREATE_OR_EMPTY, command%append))
    end subroutine command_prepare

    recursive subroutine change_environment(changes, job)
        character(len=*), intent(in) :: changes
        type(job_t), intent(inout) :: job
        integer :: first, last, equals

        allocate (job%environment)
        call environment_copy(job%environment)
        first = 1
        do while (first <= len(changes))
            last = index(changes(first:), ';') + first - 2
            if (last < first - 1) last = len(changes)
            equals = index(changes(first:last), '=')
            if (equals > 1) call environment_set(job%environment, &
                changes(first:first + equals - 2), changes(first + equals:last))
            first = last + 2
        end do
    end subroutine change_environment

    recursive subroutine wait_within_limits(command, job, run, queue, outcome, has_ended)
        type(command_t), intent(in) :: command
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        type(queue_t), intent(inout) :: queue
        type(outcome_t), intent(inout) :: outcome
        logical, intent(out) :: has_ended
        type(program_usage_t) :: usage
        type(status_t) :: status
        integer(int64) :: start, now, wall_end, cpu_check, meter_check, meter_after, beat, &
            stall_check, blocked_since
        integer :: heartbeat, stall_limit, blocked, limit

        start = time_steady()
        wall_end = NEVER
        cpu_check = NEVER
        meter_check = NEVER
        stall_check = NEVER
        beat = NEVER
        heartbeat = 0
        stall_limit = 0
        meter_after = 2*MILLISECOND
        blocked = 0
        blocked_since = start
        if (command%wall_limit > 0) then
            wall_end = start + command%wall_limit*SECOND
            heartbeat = command%heartbeat
            if (heartbeat < 0) heartbeat = setting('FO_HEARTBEAT_SECONDS', 10)
            if (command%heartbeat < 0 .and. is_quiet) heartbeat = 0
            if (heartbeat > 0) beat = start + heartbeat*SECOND
            ! One thread cannot have used that time before, and several threads
            ! keep the time by the clock. So load of the host ends nothing.
            if (command%cpu_limit > 0 .and. command%cpu_limit < command%wall_limit) &
                cpu_check = start + command%cpu_limit*SECOND
            if (command%is_measured) meter_check = start + meter_after
            stall_limit = setting('FO_IO_STALL_TIMEOUT', 300)
            if (stall_limit > 0 .and. stall_limit < command%wall_limit) &
                stall_check = start + min(stall_limit, 5)*SECOND
        end if

        limit = LIMIT_NONE
        do
            call wait_for_end(queue, min(wall_end, cpu_check, meter_check, beat, stall_check), has_ended)
            if (has_ended) return
            now = time_steady()
            if (now >= wall_end) limit = LIMIT_WALL
            if (now >= meter_check .and. limit == LIMIT_NONE) then
                ! Early and then less often, so that a short test is measured too.
                call measure(run, outcome)
                if (command%memory_limit > 0 .and. outcome%peak_kb > command%memory_limit) &
                    limit = LIMIT_MEMORY
                meter_after = min(2*meter_after, METER_STEP)
                meter_check = now + meter_after
            end if
            if (now >= cpu_check .and. limit == LIMIT_NONE) then
                call program_usage(run, usage, status)
                if (.not. status%ok()) limit = LIMIT_UNMEASURED
                if (usage%user_time >= command%cpu_limit*SECOND) limit = LIMIT_CPU
                cpu_check = now + CPU_STEP
            end if
            if (now >= stall_check .and. limit == LIMIT_NONE) then
                call program_usage(run, usage, status)
                if (usage%blocked == 0 .or. usage%blocked /= blocked) then
                    blocked = usage%blocked
                    blocked_since = now
                else if (now - blocked_since >= stall_limit*SECOND) then
                    call report_stall(command, job, blocked, stall_limit)
                    limit = LIMIT_WALL
                end if
                stall_check = now + min(stall_limit, 5)*SECOND
            end if
            if (limit /= LIMIT_NONE) exit
            if (now >= beat) then
                call report_progress(command, job, now - start)
                beat = now + heartbeat*SECOND
            end if
        end do
        outcome%limit = limit
        outcome%exit_code = 124
        outcome%wall_ms = (now - start)/MILLISECOND
        call program_usage(run, usage, status)
        if (status%ok()) outcome%cpu_ms = usage%user_time/MILLISECOND
        call program_stop(run, status, politely=.true.)
        call wait_for_end(queue, now + 3*SECOND, has_ended)
        if (has_ended) return
        call program_stop(run, status)
        call wait_for_end(queue, now + 8*SECOND, has_ended)
    end subroutine wait_within_limits

    recursive subroutine wait_for_end(queue, until, has_ended)
        type(queue_t), intent(inout) :: queue
        integer(int64), intent(in) :: until
        logical, intent(out) :: has_ended
        type(event_t) :: event
        type(status_t) :: status

        if (until == NEVER) then
            call queue_wait(queue, event, status)
        else
            call queue_wait(queue, event, status, max(0_int64, until - time_steady()))
        end if
        has_ended = event%kind == EVENT_ENDED .or. .not. status%ok()
    end subroutine wait_for_end

    recursive subroutine measure(run, outcome)
        type(program_t), intent(inout) :: run
        type(outcome_t), intent(inout) :: outcome
        type(program_usage_t) :: usage
        type(status_t) :: status

        call program_usage(run, usage, status)
        if (.not. status%ok()) return
        if (outcome%limit == LIMIT_NONE) outcome%cpu_ms = usage%user_time/MILLISECOND
        if (usage%peak_memory > 0) outcome%peak_kb = usage%peak_memory/1024
        outcome%written = usage%written
    end subroutine measure

    recursive subroutine report_progress(command, job, elapsed)
        type(command_t), intent(in) :: command
        type(job_t), intent(in) :: job
        integer(int64), intent(in) :: elapsed
        character(len=:), allocatable :: line
        character(len=20) :: seconds

        line = 'fo: command still running; output is captured'
        if (allocated(command%label)) then
            write (seconds, '(i0)') elapsed/SECOND
            line = 'fo: SLOW '//command%label//' running for '//trim(seconds)//'s'
        end if
        write (error_unit, '(a)') line
        ! Callers parse a log that is not appended to.
        if (command%append) call command_report(job, line)
    end subroutine report_progress

    recursive subroutine report_stall(command, job, process, seconds)
        type(command_t), intent(in) :: command
        type(job_t), intent(in) :: job
        integer, intent(in) :: process, seconds
        character(len=:), allocatable :: line, folder
        character(len=20) :: number, limit
        type(status_t) :: status

        write (number, '(i0)') process
        write (limit, '(i0)') seconds
        call link_read('/proc/'//trim(number)//'/cwd', folder, status)
        if (.not. status%ok()) folder = '?'
        line = 'fo: STALLED: '//about('comm')//' (pid '//trim(number)// &
            ') has been blocked in uninterruptible I/O for '//trim(limit)//'s (kernel wait '// &
            about('wchan')//', working directory '//folder//'). The file system it uses is not '// &
            'responding, so fo stops the command instead of waiting for its timeout; the blocked '// &
            'process may survive until that I/O returns. FO_IO_STALL_TIMEOUT sets this limit in '// &
            'seconds (0 disables it).'
        write (error_unit, '(a)') line
        call command_report(job, line)
    contains
        function about(name) result(text)
            character(len=*), intent(in) :: name
            character(len=:), allocatable :: text
            type(status_t) :: found

            call file_read_all('/proc/'//trim(number)//'/'//name, text, found)
            if (.not. found%ok()) text = '?'
            if (index(text, new_line('a')) > 0) text = text(:index(text, new_line('a')) - 1)
        end function about
    end subroutine report_stall

    recursive subroutine command_report(job, line)
        !! Adds a line to the log of the command.
        type(job_t), intent(in) :: job
        character(len=*), intent(in) :: line
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: text

        if (job%output%kind /= STREAM_FILE) return
        text = line//new_line('a')
        call file_info(job%output%file, info, status)
        if (status%ok()) call file_write_at(job%output%file, info%size, text, len(text, int64), status)
    end subroutine command_report

    recursive integer function setting(name, default)
        !! A number of seconds from the environment.
        character(len=*), intent(in) :: name
        integer, intent(in) :: default
        character(len=32) :: text
        integer :: status

        setting = default
        call get_environment_variable(name, text, status=status)
        if (status /= 0 .or. text == '') return
        read (text, *, iostat=status) setting
        if (status /= 0) setting = 0
        if (setting < 0) setting = default
    end function setting

end module fo_command
