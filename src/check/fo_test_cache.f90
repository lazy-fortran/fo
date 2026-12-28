module fo_test_cache
    !! The PASS cache of one-shot `fo test` and the MCP test tool, keyed
    !! exactly like Gremlin's case reuse: the input closure digest of the
    !! case (model_case_digests over the project files of the input
    !! inventory) bound to the global inputs (toolchain, driver, every input
    !! outside the project files), computed by fo_gremlin_case_inputs.
    !! A selected case whose digest equals the digest of its recorded PASS
    !! (fo_test_index) is reported `reused` and not run; a build never
    !! stands for a PASS. Only a run that ends in PASS records a digest; a
    !! failing, timed-out or flaky run records its status without one, so it
    !! can never be reused. An unknown or global input (incomplete
    !! inventory, no model digest, no toolchain or driver identity) leaves
    !! the digest empty: the case always runs.
    !!
    !! The closure also has the sources that linking alone may bring into a
    !! case: those that provide no module some unit uses. A module that uses
    !! all others and is used by none, as many libraries have, is such a
    !! source, so any edit changes every digest. After the build the linked
    !! programs say what an edit really changed. A case is therefore reused
    !! too if its PASS was recorded with the same program key: its own
    !! program, all programs of the project that are no tests, its linked
    !! shared libraries, and its closure by `use` alone.
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortstd_hash, only: sha256_string
    use fo_stat_memo, only: memo_hash_file
    use fo_build_backend, only: backend_t
    use fo_project_model, only: project_model_t, model_selection_t, model_find_case, &
        TARGET_EXECUTABLE
    use fo_build_tree, only: native_output_dir
    use fo_project_load, only: project_run_cases
    use fo_gremlin_generation, only: generation_t
    use fo_gremlin_context, only: case_identity_capture
    use fo_gremlin_case_inputs, only: generation_case_digests_ensure, generation_use_digests
    use fo_test_index, only: test_index_t, test_index_dir, test_index_load, &
        test_index_save, test_index_find, test_index_set, test_index_retain, &
        test_index_set_cost
    use fo_test_results, only: test_result_entry_t, parse_test_results
    use fo_process, only: process_self_executable
    use fo_util, only: make_tmpfile, delete_tmpfile, read_text_file_alloc
    implicit none
    private

    character(len=*), parameter :: ABSENT = 'absent'

    public :: test_cache_run, test_case_digests

contains

    subroutine test_cache_run(b, model, cases, flags, no_build, log_file, exitcode, &
            rerun, selection, case_digests, may_be_stale)
        !! project_run_cases for the cases that need to run, plus a REUSED
        !! result line for every case whose recorded PASS is current. rerun
        !! runs every case. log_file receives all results.
        type(backend_t), intent(inout) :: b
        type(project_model_t), intent(in) :: model
        integer, intent(in) :: cases(:)
        character(len=*), intent(in) :: flags, log_file
        logical, intent(in) :: no_build, rerun
        integer, intent(out) :: exitcode
        !! The case filters of executables not listed yet (project_run_cases).
        type(model_selection_t), intent(in), optional :: selection
        !! test_case_digests of the model: used when allocated, else returned.
        character(len=64), allocatable, intent(inout), optional :: case_digests(:)
        !! The programs may be older than the sources (`--no-build`), so no
        !! PASS of this run is recorded for reuse.
        logical, intent(in), optional :: may_be_stale
        character(len=64), allocatable :: digests(:), programs(:)
        type(generation_t) :: generation
        logical :: is_stale
        type(test_index_t) :: recorded
        character(len=:), allocatable :: dir, text, reused_lines
        character(len=1024) :: run_log
        integer, allocatable :: to_run(:)
        integer :: k, c, n_run, unit, ios, ierr, clock0, clock1, rate
        logical :: reused

        call system_clock(clock0, rate)
        if (present(case_digests)) then
            if (allocated(case_digests)) digests = case_digests
        end if
        if (.not. allocated(digests)) call test_case_digests(b, model, flags, digests, &
            generation)
        is_stale = .false.
        if (present(may_be_stale)) is_stale = may_be_stale
        if (present(case_digests)) case_digests = digests
        dir = test_index_dir(model, trim(b%project_dir))
        call test_index_load(dir, recorded)
        allocate (to_run(size(cases)))
        n_run = 0
        reused_lines = ''
        do k = 1, size(cases)
            c = cases(k)
            reused = .false.
            if (.not. rerun .and. len_trim(digests(c)) > 0) then
                ierr = test_index_find(recorded, model%cases(c)%name)
                if (ierr > 0) reused = recorded%status(ierr)%s == 'PASS' .and. &
                    recorded%digests(ierr)%s == trim(digests(c))
            end if
            if (reused) then
                reused_lines = reused_lines//'TEST_RESULT '//model%cases(c)%name// &
                    ' REUSED - 0.00'//achar(10)
            else
                n_run = n_run + 1
                to_run(n_run) = c
            end if
        end do

        allocate (programs(model%n_cases))
        programs = ''
        ! only programs that were just built belong to the sources
        if (n_run > 0 .and. no_build .and. .not. is_stale) then
            call program_keys(b, model, to_run(1:n_run), flags, generation, programs)
            if (.not. rerun) call reuse_programs()
        end if

        exitcode = 0
        if (n_run > 0) then
            call make_tmpfile('fo-test-run', run_log)
            call system_clock(clock0, rate)
            call project_run_cases(b, model, to_run(1:n_run), flags, no_build, &
                trim(run_log), exitcode, selection)
        end if
        open (newunit=unit, file=trim(log_file), position='append', &
            status='unknown', action='write', iostat=ios)
        if (ios == 0) then
            write (unit, '(a)', advance='no') reused_lines
            if (n_run > 0) then
                call system_clock(clock1)
                call read_text_file_alloc(trim(run_log), text, ierr)
                if (ierr == 0) write (unit, '(a)') text
                ! A runner without a run-level clock (CTest) or a record lost
                ! in the log still has the wall time fo measured around it.
                if (.not. has_wall_record(text)) write (unit, '(a,f0.2)') &
                    'TEST_WALL ', real(clock1 - clock0)/real(max(1, rate))
            else
                call system_clock(clock1)
                write (unit, '(a,f0.2)') 'TEST_WALL ', &
                    real(clock1 - clock0)/real(max(1, rate))
            end if
            close (unit)
        end if
        if (n_run == 0) return
        call delete_tmpfile(trim(run_log))
        if (is_stale) digests = ''
        call record_results(dir, model, digests, programs, log_file)

    contains

        subroutine reuse_programs()
            !! Takes the cases out of to_run whose programs are unchanged, and
            !! records their PASS under the digests of the present sources.
            integer :: i, at, kept

            kept = 0
            do i = 1, n_run
                c = to_run(i)
                at = test_index_find(recorded, model%cases(c)%name)
                reused = .false.
                if (at > 0 .and. len_trim(programs(c)) > 0) reused = &
                    recorded%status(at)%s == 'PASS' .and. &
                    recorded%programs(at)%s == trim(programs(c))
                if (reused) then
                    call test_index_set(recorded, model%cases(c)%name, 'PASS', &
                        trim(digests(c)), programs(c))
                    reused_lines = reused_lines//'TEST_RESULT '// &
                        model%cases(c)%name//' REUSED - 0.00'//achar(10)
                else
                    kept = kept + 1
                    to_run(kept) = c
                end if
            end do
            if (kept < n_run) call test_index_save(dir, recorded, ierr)
            n_run = kept
        end subroutine reuse_programs
    end subroutine test_cache_run

    subroutine program_keys(b, model, cases, flags, generation, keys)
        !! '' for a case whose program is not known.
        type(backend_t), intent(inout) :: b
        type(project_model_t), intent(in) :: model
        integer, intent(in) :: cases(:)
        character(len=*), intent(in) :: flags
        type(generation_t), intent(inout) :: generation
        character(len=64), intent(inout) :: keys(:)
        character(len=64), allocatable :: digests(:), by_use(:), own(:)
        character(len=:), allocatable :: others
        logical, allocatable :: is_test(:)
        integer :: k, c, t

        if (.not. allocated(generation%model)) &
            call test_case_digests(b, model, flags, digests, generation)
        if (.not. allocated(generation%model)) return
        call generation_use_digests(generation, trim(b%project_dir), by_use)
        if (.not. allocated(by_use)) return
        allocate (is_test(model%n_targets), own(model%n_targets))
        is_test = .false.
        own = ''
        do c = 1, model%n_cases
            t = model%cases(c)%command_target
            if (t > 0) is_test(t) = .true.
        end do
        ! a case may start any other program of the project, or load a library
        others = ''
        do t = 1, model%n_targets
            if (is_test(t)) cycle
            if (model%targets(t)%kind == TARGET_EXECUTABLE) then
                others = others//'|'//program_hash(t, 'bin')//'|'//program_hash(t, 'app')
            else if (is_loaded(t)) then
                others = others//'|'//program_hash(t, 'bin')
            end if
        end do
        do k = 1, size(cases)
            c = cases(k)
            t = model%cases(c)%command_target
            if (t < 1 .or. len_trim(by_use(c)) == 0) cycle
            if (len_trim(own(t)) == 0) own(t) = program_hash(t, 'bin')
            if (own(t) == ABSENT) cycle
            keys(c) = sha256_string('fo-case-program-v1|'//by_use(c)//'|'//own(t)//others)
        end do

    contains

        logical function is_loaded(t)
            !! Not a static library, which is in the programs already.
            integer, intent(in) :: t
            integer :: n

            is_loaded = .false.
            if (.not. allocated(model%targets(t)%artifact)) return
            n = len(model%targets(t)%artifact)
            if (n > 2) is_loaded = model%targets(t)%artifact(n - 1:) /= '.a'
        end function is_loaded

        character(len=64) function program_hash(t, kind) result(hash)
            integer, intent(in) :: t
            character(len=*), intent(in) :: kind
            character(len=:), allocatable :: path
            integer :: failed

            hash = ABSENT
            if (model%backend == 'fpm') then
                ! the model names the tree of the default flags
                path = native_output_dir(trim(b%project_dir), flags, kind)//'/'//model%targets(t)%name
            else
                if (.not. allocated(model%targets(t)%artifact)) return
                path = model%targets(t)%artifact
            end if
            call memo_hash_file(path, hash, failed)
            if (failed /= 0) hash = ABSENT
        end function program_hash
    end subroutine program_keys

    logical function has_wall_record(text)
        !! A `TEST_WALL` record starting a line of the run log.
        character(len=:), allocatable, intent(in) :: text

        has_wall_record = .false.
        if (.not. allocated(text)) return
        has_wall_record = index(text, 'TEST_WALL ') == 1 .or. &
            index(text, achar(10)//'TEST_WALL ') > 0
    end function has_wall_record

    subroutine test_case_digests(b, model, flags, digests, inputs)
        !! Input closure digest of every model case, the key under which a
        !! PASS of that case is recorded and reused; '' = never reused.
        type(backend_t), intent(inout) :: b
        type(project_model_t), intent(in) :: model
        character(len=*), intent(in) :: flags
        character(len=64), allocatable, intent(out) :: digests(:)
        !! What the digests were made of, without a model if they are unknown.
        type(generation_t), intent(out), optional :: inputs
        type(generation_t) :: generation
        character(len=4096) :: executable
        character(len=64) :: driver
        integer :: ierr
        logical :: found, ok

        allocate (digests(model%n_cases))
        digests = ''
        call process_self_executable(executable, found)
        if (.not. found) return
        ! Hashing the whole driver image costs more than the rest of a warm run.
        call memo_hash_file(trim(executable), driver, ierr)
        if (ierr /= 0) return
        call case_identity_capture(b, driver, flags, generation, ok, configured=.true.)
        if (.not. ok) return
        ! The build profile and --flag text change what the cases run.
        generation%toolchain_key = sha256_string(generation%toolchain_key// &
            '|flags|'//trim(flags))
        allocate (generation%model)
        generation%model = model
        generation%model_root = trim(b%project_dir)
        call generation_case_digests_ensure(generation, trim(b%project_dir))
        if (.not. allocated(generation%case_digests)) return
        digests = generation%case_digests
        if (present(inputs)) inputs = generation
    end subroutine test_case_digests

    subroutine record_results(dir, model, digests, programs, log_file)
        !! Record the status of every case of the log: PASS with its digest,
        !! any other verdict without one. Skipped, untested and reused cases
        !! keep their record.
        character(len=*), intent(in) :: dir, log_file
        type(project_model_t), intent(in) :: model
        character(len=64), intent(in) :: digests(:), programs(:)
        type(test_result_entry_t), allocatable :: entries(:)
        type(test_index_t) :: recorded
        character(len=:), allocatable :: broken, repaired
        integer :: n_entries, ierr, i, c, k, n_broken, n_repaired

        call parse_test_results(log_file, entries, n_entries, ierr)
        if (ierr /= 0) return
        call test_index_load(dir, recorded)
        broken = ''
        repaired = ''
        n_broken = 0
        n_repaired = 0
        do i = 1, n_entries
            c = model_find_case(model, trim(entries(i)%name))
            if (c == 0) cycle
            k = test_index_find(recorded, model%cases(c)%name)
            if (k > 0) then
                if (recorded%status(k)%s == 'PASS' .and. is_failure(entries(i)%status)) &
                    call note(broken, n_broken, model%cases(c)%name)
                if (is_failure(recorded%status(k)%s) .and. entries(i)%status == 'PASS') &
                    call note(repaired, n_repaired, model%cases(c)%name)
            end if
            select case (trim(entries(i)%status))
            case ('PASS')
                call test_index_set(recorded, model%cases(c)%name, 'PASS', &
                    trim(digests(c)), programs(c))
            case ('FAIL', 'TIMEOUT', 'LIMIT', 'FLAKY')
                call test_index_set(recorded, model%cases(c)%name, &
                    trim(entries(i)%status), '')
            end select
            if (entries(i)%cpu_ms >= 0 .or. entries(i)%peak_rss_kb >= 0) &
                call test_index_set_cost(recorded, model%cases(c)%name, &
                entries(i)%cpu_ms, entries(i)%peak_rss_kb, entries(i)%write_bytes)
        end do
        call test_index_retain(recorded, model)
        call test_index_save(dir, recorded, ierr)
        if (n_repaired > 0) write (error_unit, '(a,i0,a)') &
            'fo: passes again: ', n_repaired, repaired
        if (n_broken > 0) write (error_unit, '(a,i0,a)') &
            'fo: newly failing: ', n_broken, broken

    contains

        logical function is_failure(status)
            character(len=*), intent(in) :: status

            is_failure = any(status == [character(len=7) :: 'FAIL', 'TIMEOUT', 'LIMIT'])
        end function is_failure

        subroutine note(list, n, name)
            !! The first names, in lines of their own.
            character(len=:), allocatable, intent(inout) :: list
            integer, intent(inout) :: n
            character(len=*), intent(in) :: name
            integer, parameter :: MOST = 20

            n = n + 1
            if (n <= MOST) list = list//achar(10)//'  '//name
            if (n == MOST + 1) list = list//achar(10)//'  ...'
        end subroutine note
    end subroutine record_results

end module fo_test_cache
