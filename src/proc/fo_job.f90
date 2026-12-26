module fo_job
    !! Programs that run while fo goes on, known by their process number.
    !! Everything such a program started ends with it, and it ends with fo,
    !! unless it is started to stay.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_command, only: command_prepare, command_report, command_t
    use fortstd_program, only: event_t, job_t, program_close, program_result, program_result_t, &
        program_start, program_stop, program_t, queue_close, queue_open, queue_program, queue_t, &
        queue_wait
    use fortstd_status, only: status_t, STD_ERR_BUSY, STD_ERR_NOT_FOUND
    use fortstd_system, only: file_close, folder_close
    implicit none
    private

    public :: job_start, job_poll, job_cancel

    !! As the system numbers them, which callers report.
    integer, parameter, public :: JOB_NOT_FOUND = 2, JOB_UNKNOWN = 3, JOB_REFUSED = 5, &
        JOB_STILL_THERE = 110

    integer(int64), parameter :: SECOND = 1000000000_int64

    type :: entry_t
        integer :: number = 0
        type(program_t) :: run
    end type entry_t

    type(entry_t), allocatable, save :: running(:)

contains

    subroutine job_start(command, number, error, stays)
        type(command_t), intent(in) :: command
        integer, intent(out) :: number, error
        logical, intent(in), optional :: stays      !! after the end of fo
        type(entry_t) :: entry
        type(job_t) :: job
        type(status_t) :: status, other

        number = 0
        error = 0
        call command_prepare(command, job, status)
        if (present(stays)) job%leave_descendants = stays
        if (status%ok()) call program_start(entry%run, job, status)
        if (status%ok()) then
            number = int(entry%run%handle)
            entry%number = number
            if (.not. allocated(running)) allocate (running(0))
            running = [running, entry]
        else
            error = merge(JOB_NOT_FOUND, JOB_REFUSED, status%code == STD_ERR_NOT_FOUND)
            call command_report(job, 'fo: '//status%message)
        end if
        call file_close(job%output%file, other)
        call folder_close(job%folder, other)
    end subroutine job_start

    subroutine job_poll(number, has_ended, exit_code)
        !! An ended program is known no longer.
        integer, intent(in) :: number
        logical, intent(out) :: has_ended
        integer, intent(out) :: exit_code
        type(program_result_t) :: result
        type(status_t) :: status
        integer :: k

        k = position(number)
        has_ended = k == 0
        exit_code = merge(JOB_UNKNOWN, 0, has_ended)
        if (has_ended) return
        call program_result(running(k)%run, result, status)
        if (status%code == STD_ERR_BUSY) return
        if (status%ok()) then
            has_ended = .true.
            exit_code = result%exit_code
            call forget(k)
        else
            exit_code = JOB_REFUSED
        end if
    end subroutine job_poll

    subroutine job_cancel(number, error)
        !! The program gets two seconds to end by itself.
        integer, intent(in) :: number
        integer, intent(out) :: error
        type(queue_t) :: queue
        type(event_t) :: event
        type(program_result_t) :: result
        type(status_t) :: status, other
        integer :: k

        error = JOB_UNKNOWN
        k = position(number)
        if (k == 0) return
        error = 0
        call program_result(running(k)%run, result, status)
        if (status%code == STD_ERR_BUSY) then
            call queue_open(queue, status)
            if (status%ok()) call queue_program(queue, running(k)%run, 1, status)
            if (status%ok()) then
                call program_stop(running(k)%run, status, politely=.true.)
                call queue_wait(queue, event, status, 2*SECOND)
            end if
            call program_result(running(k)%run, result, status)
            if (.not. status%ok()) then
                call program_stop(running(k)%run, status)
                call queue_wait(queue, event, status, 5*SECOND)
                call program_result(running(k)%run, result, status)
            end if
            call queue_close(queue, other)
        end if
        if (status%ok()) then
            call forget(k)
        else
            error = JOB_STILL_THERE
        end if
    end subroutine job_cancel

    integer function position(number)
        integer, intent(in) :: number

        position = 0
        if (allocated(running)) position = findloc(running%number, number, 1)
    end function position

    subroutine forget(k)
        integer, intent(in) :: k
        type(status_t) :: status

        call program_close(running(k)%run, status)
        running = [running(:k - 1), running(k + 1:)]
    end subroutine forget

end module fo_job
