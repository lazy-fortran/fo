module fo_cases
    !! Runs tests side by side and keeps what passed. A test runs again only if
    !! its program or a file it reads has changed.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_build, only: OUT, run_begin, run_t, run_take
    use fo_store, only: product_t, store_find, store_note
    use fo_text, only: environment, LINE, natural, say, seconds, stop_with
    use fortstd_map, only: str_map_t
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, program_stop, queue_close, &
        queue_open, queue_t
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, split, str
    use fortstd_json_build, only: json_array_end, json_array_start, json_builder_t, json_key, json_key_bool, json_key_int, &
        json_key_string, json_new, json_object_end, json_object_start, json_to_string
    use fortstd_system, only: file_read_all, file_write_all, folder_create, system_cores, system_memory, time_steady
    implicit none
    private

    character(len=*), parameter :: HISTORY = OUT // 'times'
    integer(int64), parameter :: SECOND = 1000000000_int64
    integer, parameter :: SKIPPED = 77              !! exit status of a test that cannot run here, as for Automake

    type, public :: case_t
        character(len=:), allocatable :: name
        character(len=:), allocatable :: key        ! of all it depends on
        type(job_t) :: job
        integer :: limit = 0                        ! seconds
        integer :: cores = 1                        ! it keeps busy
        integer(int64) :: time = -1, memory = 0     ! of this or the last run
        logical :: failed_before = .false.
        logical :: has_passed = .false., was_run = .false., was_skipped = .false.
        character(len=:), allocatable :: reason, output
    end type case_t

    type, public :: how_t
        logical :: again = .false.                  ! also what has passed
        logical :: is_json = .false., is_quiet = .false.
        logical :: stops_early = .false.
    end type how_t

    public :: cases_run

contains

    subroutine cases_run(cases, how, n_failed)
        type(case_t), intent(inout) :: cases(:)
        type(how_t), intent(in) :: how
        integer, intent(out) :: n_failed
        integer, allocatable :: order(:)
        type(run_t), allocatable :: runs(:)
        type(queue_t) :: queue
        type(status_t) :: status
        type(program_result_t) :: result
        type(string_list_t) :: common
        type(product_t), allocatable :: products(:)
        character(len=:), allocatable :: note
        integer(int64) :: start, room, used, now
        integer, allocatable :: item(:)
        logical, allocatable :: is_late(:)
        integer :: k, n, first, slot, n_running, cores, busy, n_reused, width, i
        logical :: found, has_stopped

        start = time_steady()
        call read_history(cases)
        n_failed = 0
        n_reused = 0
        n = 0
        allocate (order(size(cases)))
        do k = 1, size(cases)
            cases(k)%reason = ''
            cases(k)%output = ''
            if (.not. how%again .and. .not. cases(k)%failed_before) then
                call store_find(cases(k)%key, products, note, found)
                if (found) then
                    cases(k)%has_passed = .true.
                    n_reused = n_reused + 1
                    cycle
                end if
            end if
            n = n + 1
            order(n) = k
        end do
        if (n > 0) then
            call sort_by_need(cases, order(:n))
            cores = system_cores()
            width = min(n, cores)
            allocate (runs(width), item(width))
            item = 0
            allocate (is_late(width), source=.false.)
            call folder_create(OUT // 'log', status, parents=.true.)
            call environment_copy(common)
            call environment_set(common, 'FO_INSIDE', '1')
            ! threads of tests side by side share the cores, and two at least find races
            if (len(environment('OMP_NUM_THREADS')) == 0) &
                call environment_set(common, 'OMP_NUM_THREADS', str(max(2, cores/width)))
            if (len(environment('OMP_WAIT_POLICY')) == 0) call environment_set(common, 'OMP_WAIT_POLICY', 'passive')
            room = system_memory()/2
            used = 0
            busy = 0
            call queue_open(queue, status)
            if (.not. status%ok()) call stop_with(status%message)
            first = 1
            n_running = 0
            has_stopped = .false.
            do
                do while (first <= n .and. n_running < width .and. .not. has_stopped)
                    k = order(first)
                    cases(k)%cores = min(cases(k)%cores, cores)
                    if (n_running > 0 .and. (used + cases(k)%memory > room .or. busy + cases(k)%cores > cores)) exit
                    first = first + 1
                    do slot = 1, width
                        if (item(slot) == 0) exit
                    end do
                    call add_environment(cases(k)%job, common)
                    call run_begin(runs(slot), cases(k)%job, k, slot, queue)
                    item(slot) = k
                    is_late(slot) = .false.
                    used = used + cases(k)%memory
                    busy = busy + cases(k)%cores
                    n_running = n_running + 1
                end do
                if (n_running == 0) exit
                call run_take(runs, queue, slot, result, limit=SECOND)
                now = time_steady()
                do i = 1, width
                    if (item(i) == 0 .or. i == slot .or. is_late(i)) cycle
                    if (now - runs(i)%started < cases(item(i))%limit*SECOND) cycle
                    is_late(i) = .true.
                    call program_stop(runs(i)%program, status)
                end do
                if (slot == 0) cycle
                k = item(slot)
                item(slot) = 0
                runs(slot)%item = 0
                n_running = n_running - 1
                used = used - cases(k)%memory
                busy = busy - cases(k)%cores
                cases(k)%was_run = .true.
                cases(k)%time = now - runs(slot)%started
                cases(k)%memory = result%peak_memory
                cases(k)%output = runs(slot)%text(:runs(slot)%n)
                cases(k)%has_passed = result%exit_code == 0 .and. .not. is_late(slot)
                cases(k)%was_skipped = result%exit_code == SKIPPED .and. .not. is_late(slot)
                if (cases(k)%has_passed) then
                    call store_note(cases(k)%key, '')
                else if (cases(k)%was_skipped) then
                    if (.not. how%is_json) call say('skipped ' // one_line(cases(k)))
                else
                    n_failed = n_failed + 1
                    cases(k)%reason = 'exit ' // str(result%exit_code)
                    if (result%exit_code > 128) cases(k)%reason = 'signal ' // str(result%exit_code - 128)
                    if (is_late(slot)) cases(k)%reason = 'stopped after ' // str(cases(k)%limit) // ' s'
                    call tell_failure(cases(k), how)
                    if (how%stops_early) has_stopped = .true.
                end if
            end do
            call queue_close(queue, status)
            call write_history(cases)
        end if
        call tell_all(cases, how, n_failed, n_reused, time_steady() - start)
    end subroutine cases_run

    subroutine add_environment(job, common)
        !! `common` below what the job sets itself.
        type(job_t), intent(inout) :: job
        type(string_list_t), intent(in) :: common
        type(string_list_t) :: own
        integer :: k, equals
        if (allocated(job%environment)) own = job%environment
        job%environment = common
        do k = 1, own%n
            equals = index(own%items(k)%s, '=')
            call environment_set(job%environment, own%items(k)%s(:equals - 1), own%items(k)%s(equals + 1:))
        end do
    end subroutine add_environment

    subroutine sort_by_need(cases, order)
        !! What failed last first, then the longest, so that nothing long is left
        !! at the end. New ones count as long.
        type(case_t), intent(in) :: cases(:)
        integer, intent(inout) :: order(:)
        integer(int64), allocatable :: weight(:)
        integer(int64) :: w
        integer :: k, i, o, gap
        allocate (weight(size(order)))
        do k = 1, size(order)
            weight(k) = cases(order(k))%time
            if (weight(k) < 0) weight(k) = huge(w)/4
            if (cases(order(k))%failed_before) weight(k) = huge(w)/2
        end do
        gap = size(order)/2
        do while (gap > 0)
            do k = gap + 1, size(order)
                w = weight(k)
                o = order(k)
                i = k
                do while (i > gap)
                    if (weight(i - gap) >= w) exit
                    weight(i) = weight(i - gap)
                    order(i) = order(i - gap)
                    i = i - gap
                end do
                weight(i) = w
                order(i) = o
            end do
            gap = gap/2
        end do
    end subroutine sort_by_need

    subroutine tell_failure(one, how)
        type(case_t), intent(in) :: one
        type(how_t), intent(in) :: how
        integer, parameter :: MOST = 60             ! lines
        type(status_t) :: status
        character(len=:), allocatable :: path, text
        integer :: k, first, n
        path = one%name
        do k = 1, len(path)
            if (index('/: *', path(k:k)) > 0) path(k:k) = '_'
        end do
        path = OUT // 'log/' // path
        call file_write_all(path, one%output, status)
        if (how%is_json) return
        call say('FAIL ' // one%name // ' (' // one%reason // ', ' // seconds(one%time) // ')')
        text = one%output
        n = 0
        first = len(text)
        do while (first > 1 .and. n < MOST)
            first = index(text(:first - 1), LINE, back=.true.)
            n = n + 1
        end do
        if (first > 1) call say('... the start is in ' // path)
        text = text(first + 1:)
        if (len(text) == 0) return
        if (text(len(text):) == LINE) text = text(:len(text) - 1)
        call say(text)
    end subroutine tell_failure

    function one_line(one) result(text)
        !! The name and why it was skipped, which the test writes first.
        type(case_t), intent(in) :: one
        character(len=:), allocatable :: text
        text = one%output
        text = text(:index(text // LINE, LINE) - 1)
        if (len(text) > 0) text = ': ' // text
        text = one%name // text
    end function one_line

    subroutine tell_all(cases, how, n_failed, n_reused, time)
        type(case_t), intent(in) :: cases(:)
        type(how_t), intent(in) :: how
        integer, intent(in) :: n_failed, n_reused
        integer(int64), intent(in) :: time
        type(json_builder_t) :: j
        character(len=:), allocatable :: text
        integer :: k, n_run, n_skipped
        n_skipped = count(cases%was_skipped)
        n_run = count(cases%was_run) - n_skipped
        if (how%is_json) then
            j = json_new()
            call json_object_start(j)
            call json_key_bool(j, 'ok', n_failed == 0)
            call json_key_int(j, 'tests', size(cases))
            call json_key_int(j, 'run', n_run)
            call json_key_int(j, 'passed_before', n_reused)
            call json_key_int(j, 'skipped', n_skipped)
            call json_key_int(j, 'milliseconds', int(time/1000000))
            call json_key(j, 'failed')
            call json_array_start(j)
            do k = 1, size(cases)
                if (cases(k)%has_passed .or. cases(k)%was_skipped .or. .not. cases(k)%was_run) cycle
                call json_object_start(j)
                call json_key_string(j, 'name', cases(k)%name)
                call json_key_string(j, 'reason', cases(k)%reason)
                call json_key_int(j, 'milliseconds', int(cases(k)%time/1000000))
                call json_key_string(j, 'output', cases(k)%output(max(1, len(cases(k)%output) - 4000):))
                call json_object_end(j)
            end do
            call json_array_end(j)
            call json_object_end(j)
            text = json_to_string(j)
            call say(text)
            return
        end if
        if (size(cases) == 0) then
            call say('no tests')
            return
        end if
        text = str(size(cases) - n_skipped) // ' tests'
        if (n_failed > 0) text = text // ', ' // str(n_failed) // ' FAILED'
        if (n_failed == 0) text = text // ' passed'
        if (n_skipped > 0) text = text // ', ' // str(n_skipped) // ' skipped'
        if (n_run + n_reused + n_skipped < size(cases)) &
            text = text // ', ' // str(size(cases) - n_run - n_reused - n_skipped) // ' not run'
        text = text // ' (' // str(n_run) // ' run, ' // str(n_reused) // ' unchanged, ' // seconds(time) // ')'
        call say(text)
    end subroutine tell_all

    ! time and memory of earlier runs

    subroutine read_history(cases)
        type(case_t), intent(inout) :: cases(:)
        type(string_list_t) :: lines, parts
        type(str_map_t) :: at
        type(status_t) :: status
        character(len=:), allocatable :: text
        integer(int64) :: v
        integer :: k
        call file_read_all(HISTORY, text, status)
        if (.not. status%ok()) return
        do k = 1, size(cases)
            call at%set(cases(k)%name, int(k, int64))
        end do
        lines = split(text, LINE)
        do k = 1, lines%n
            parts = split(lines%items(k)%s, achar(9))
            if (parts%n /= 4) cycle
            if (.not. at%get(parts%items(1)%s, v)) cycle
            cases(v)%time = natural(parts%items(2)%s)
            cases(v)%memory = max(0_int64, natural(parts%items(3)%s))
            cases(v)%failed_before = parts%items(4)%s == 'failed'
        end do
    end subroutine read_history

    subroutine write_history(cases)
        type(case_t), intent(in) :: cases(:)
        type(string_list_t) :: lines
        type(str_map_t) :: at
        type(status_t) :: status
        character(len=:), allocatable :: text, old
        integer :: k
        do k = 1, size(cases)
            if (cases(k)%was_run) call at%set(cases(k)%name, int(k, int64))
        end do
        call file_read_all(HISTORY, old, status)
        if (.not. status%ok()) old = ''
        lines = split(old, LINE)
        text = ''
        do k = 1, lines%n
            if (len(lines%items(k)%s) == 0) cycle
            if (.not. at%has(lines%items(k)%s(:index(lines%items(k)%s, achar(9)) - 1))) text = text // lines%items(k)%s // LINE
        end do
        do k = 1, size(cases)
            if (cases(k)%was_run) text = text // cases(k)%name // achar(9) // str(cases(k)%time) // achar(9) // &
                str(cases(k)%memory) // achar(9) // trim(merge('passed', 'failed', cases(k)%has_passed)) // LINE
        end do
        call file_write_all(HISTORY, text, status)
    end subroutine write_history

end module fo_cases
