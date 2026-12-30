module fo_check
    use, intrinsic :: iso_fortran_env, only: real64
    use fo_util, only: make_tmpfile, delete_tmpfile, wall_time_seconds
    use fo_scan, only: scan_unit_t, scan_dir, MAX_NAME, MAX_PATH, &
        scan_provides_name
    use fortsched_dag, only: dag_t, dag_topo_sort, dag_affected_set
    use fo_dag_bridge, only: build_dag_from_units, dag_find_source_provider
    use fo_process, only: process_run_argv_logged, argv_push
    use fo_build_backend, only: backend_t, detect_backend, backend_build, &
        BACKEND_NONE
    use fo_project_load, only: project_run_affected, project_changed_files
    use fortstd_string, only: string_t
    use fo_cache, only: cache_t, cache_init, cache_lookup, cache_key_for, &
        cache_action_mod_key, hash_mod_file, HASH_LEN
    use fo_diagnostics, only: diagnostic_t, diagnostic_from_log, is_runner_crash
    use fo_fs, only: fs_collect_files
    use fo_test_results, only: read_logical_line
    use fo_reserve, only: reserve
    use fo_language, only: check_changed, message_t
    implicit none
    private
    public :: check_result_t, test_result_t, fo_check_run, fo_changed_modules
    public :: check_passed, should_report_language
    public :: collect_failed_test_names


    type :: test_result_t
        character(len=:), allocatable :: name
        integer :: n_pass = 0
        integer :: n_fail = 0
        character(len=8) :: status = ''
    end type test_result_t

    type :: check_result_t
        logical :: build_ok = .false.
        logical :: tests_ok = .false.
        !! What fortcheck finds in the changed files.
        type(message_t), allocatable :: findings(:)
        character(len=:), allocatable :: not_checked
        integer :: n_modules = 0
        integer :: n_cached = 0
        integer :: n_changed = 0
        integer :: n_affected = 0
        integer :: n_ext_deps = 0
        integer :: n_in_cycle = 0
        real :: elapsed = 0.0
        character(len=512) :: error_msg = ''
        character(len=32) :: stage = 'done'
        character(len=4096) :: target = ''
        character(len=512) :: summary = ''
        character(len=256) :: hint = ''
        character(len=256) :: rerun = ''
        character(len=512) :: log_path = ''
        character(len=256) :: diag_file = ''
        integer :: diag_line = 0
        integer :: diag_column = 0
        type(test_result_t), allocatable :: test_results(:)
        integer :: n_test_results = 0
        ! -1 means the backend did not report an affected-case count.
        integer :: n_tests_selected = -1
        character(len=:), allocatable :: failed_tests(:)
        integer :: n_failed_tests = 0
    end type check_result_t

contains

    logical function check_passed(res)
        type(check_result_t), intent(in) :: res

        check_passed = res%build_ok .and. res%tests_ok
        if (allocated(res%findings)) check_passed = check_passed .and. size(res%findings) == 0
    end function check_passed

    logical function should_report_language(res) result(report)
        !! The compiler decides whether a build is right. Its first failure
        !! is followed by all mistakes that the rules of the language show.
        type(check_result_t), intent(in) :: res

        report = .not. res%build_ok .and. trim(res%stage) == 'build'
    end function should_report_language

    subroutine fo_changed_modules(dir, dag, changed_ids, n_changed, &
            affected_ids, n_affected, n_cached, ierr, &
            n_in_cycle, filenames, is_test_arr)
        character(len=*), intent(in) :: dir
        type(dag_t), intent(out) :: dag
        integer, allocatable, intent(out) :: changed_ids(:), affected_ids(:)
        integer, intent(out) :: n_changed, n_affected
        integer, intent(out) :: n_cached, ierr
        integer, intent(out), optional :: n_in_cycle
        character(len=MAX_PATH), allocatable, optional, intent(out) :: filenames(:)
        logical, allocatable, optional, intent(out) :: is_test_arr(:)

        type(scan_unit_t), allocatable :: units(:)
        type(cache_t) :: c
        integer :: n_units
        character(len=512) :: project_dir
        integer, allocatable :: order(:)
        integer :: n_order
        integer :: i, node_id, n_dep_keys
        character(len=HASH_LEN), allocatable :: keys(:)
        character(len=HASH_LEN), allocatable :: mod_keys(:)
        character(len=HASH_LEN), allocatable :: dep_keys(:)
        character(len=256) :: compiler
        character(len=MAX_NAME), allocatable :: ext_names(:)
        character(len=HASH_LEN), allocatable :: ext_keys(:)
        integer :: n_ext
        character(len=MAX_PATH), allocatable :: local_filenames(:)
        logical, allocatable :: local_is_test_arr(:)
        logical :: has_cycle, found_mod_key, native, git_ok
        type(string_t), allocatable :: edited(:)
        character(len=:), allocatable :: reason
        integer :: j

        ierr = 0
        n_changed = 0
        n_affected = 0
        n_cached = 0
        n_ext = 0
        call find_project_dir(dir, project_dir)
        if (len_trim(project_dir) == 0) then
            ierr = 1
            return
        end if

        call scan_dir(trim(project_dir), units, n_units, ierr)
        if (ierr /= 0) return

        call build_dag_from_units(units, n_units, dag, local_filenames, &
            local_is_test_arr)
        associate (n => dag%n_nodes)
            allocate (order(n), keys(n), mod_keys(n), changed_ids(n), affected_ids(n))
        end associate
        if (present(filenames)) filenames = local_filenames
        if (present(is_test_arr)) is_test_arr = local_is_test_arr
        call dag_topo_sort(dag, order, n_order, has_cycle)
        if (present(n_in_cycle)) n_in_cycle = dag%n_nodes - n_order
        ierr = 0

        ! Only a native build records its actions in the cache. In a CMake
        ! project the modules that differ from Git HEAD are the changed ones,
        ! as in fo test --only-changed.
        inquire (file=trim(project_dir)//'/fpm.toml', exist=native)
        if (.not. native) then
            call project_changed_files(trim(project_dir), edited, git_ok, reason)
            if (git_ok) then
                do i = 1, dag%n_nodes
                    do j = 1, size(edited)
                        if (trim(local_filenames(i)) /= &
                            trim(project_dir)//'/'//edited(j)%s) cycle
                        n_changed = n_changed + 1
                        changed_ids(n_changed) = i
                        exit
                    end do
                end do
                n_cached = dag%n_nodes - n_changed
                if (n_changed > 0) call dag_affected_set(dag, changed_ids, &
                    n_changed, affected_ids, n_affected)
                return
            end if
        end if

        call detect_compiler(compiler)
        call cache_init(c, ierr)
        if (ierr /= 0) return

        ! collect and hash external deps (modules used but not in DAG)
        call collect_external_dep_hashes(units, n_units, dag, project_dir, &
            ext_names, ext_keys, n_ext)

        keys = ''
        mod_keys = ''
        do i = 1, n_order
            node_id = order(i)

            call collect_dep_keys_source_order(units, n_units, dag, &
                local_filenames(node_id), &
                mod_keys, ext_names, ext_keys, n_ext, &
                dep_keys, n_dep_keys)

            keys(node_id) = cache_key_for( &
                local_filenames(node_id), compiler, '', &
                dep_keys, n_dep_keys)

            if (cache_lookup(c, keys(node_id))) then
                n_cached = n_cached + 1
                call cache_action_mod_key(c, keys(node_id), mod_keys(node_id), &
                    found_mod_key)
            else
                n_changed = n_changed + 1
                changed_ids(n_changed) = node_id
            end if
        end do

        if (n_changed > 0) then
            call dag_affected_set(dag, changed_ids, n_changed, &
                affected_ids, n_affected)
        end if

    end subroutine fo_changed_modules

    subroutine collect_external_dep_hashes(units, n_units, dag, project_dir, &
            ext_names, ext_keys, n_ext)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        type(dag_t), intent(in) :: dag
        character(len=*), intent(in) :: project_dir
        character(len=MAX_NAME), allocatable, intent(out) :: ext_names(:)
        character(len=HASH_LEN), allocatable, intent(out) :: ext_keys(:)
        integer, intent(out) :: n_ext

        integer :: i, j, k
        character(len=MAX_NAME) :: dep_name
        character(len=512) :: modpath
        logical :: found, already

        n_ext = 0
        ! Every external module enters the keys: the distinct names are at
        ! most all dependency references.
        allocate (ext_names(max(1, sum(units(1:n_units)%n_deps))))
        allocate (ext_keys(size(ext_names)))

        do i = 1, n_units
            do j = 1, units(i)%n_deps
                dep_name = units(i)%deps(j)
                if (dag_find_source_provider(units, n_units, dag, dep_name) > 0) cycle

                ! skip if already collected
                already = .false.
                do k = 1, n_ext
                    if (trim(ext_names(k)) == trim(dep_name)) then
                        already = .true.
                        exit
                    end if
                end do
                if (already) cycle

                ! search for .mod file in build directories
                call find_mod_file(dep_name, project_dir, modpath, found)
                if (found) then
                    n_ext = n_ext + 1
                    ext_names(n_ext) = dep_name
                    call hash_mod_file(modpath, ext_keys(n_ext))
                end if
            end do
        end do
    end subroutine collect_external_dep_hashes

    subroutine find_mod_file(modname, project_dir, modpath, found)
        character(len=*), intent(in) :: modname
        character(len=*), intent(in) :: project_dir
        character(len=*), intent(out) :: modpath
        logical, intent(out) :: found

        character(len=MAX_NAME) :: lower_name
        integer :: i

        found = .false.
        modpath = ''

        lower_name = modname
        do i = 1, len_trim(lower_name)
            if (iachar(lower_name(i:i)) >= iachar('A') .and. &
                iachar(lower_name(i:i)) <= iachar('Z')) then
                lower_name(i:i) = achar(iachar(lower_name(i:i)) + 32)
            end if
        end do

        block
            character(len=512) :: cc_file, dep_dir, mod_file, candidate, best
            character(len=512) :: gfdir
            character(len=512), allocatable :: dep_items(:), gf_dirs(:)
            integer :: n_dep, n_gf, k
            logical :: exists

            cc_file = trim(project_dir)//'/build/compile_commands.json'
            dep_dir = trim(project_dir)//'/build/dependencies'
            mod_file = trim(lower_name)//'.mod'
            best = ''

            ! Candidate 1: build/fo/mod/<lower>.mod
            candidate = trim(project_dir)//'/build/fo/mod/'//trim(mod_file)
            inquire (file=trim(candidate), exist=exists)
            if (exists) call keep_smaller(best, candidate)

            ! Candidate 2: build/gfortran_* dirs from compile_commands.json
            call collect_gfortran_dirs(trim(cc_file), trim(project_dir), gf_dirs, n_gf)
            do k = 1, n_gf
                gfdir = gf_dirs(k)
                candidate = trim(gfdir)//'/'//trim(mod_file)
                inquire (file=trim(candidate), exist=exists)
                if (exists) call keep_smaller(best, candidate)
            end do

            ! Candidate 3: recursively under build/dependencies as <lower>.mod
            call fs_collect_files(trim(dep_dir), '', trim(mod_file), '', &
                dep_items, n_dep)
            do k = 1, n_dep
                if (basename_eq(trim(dep_items(k)), trim(mod_file))) &
                    call keep_smaller(best, dep_items(k))
            end do

            if (len_trim(best) > 0) then
                modpath = trim(best)
                found = .true.
            end if
        end block
    end subroutine find_mod_file

    subroutine keep_smaller(best, candidate)
        !! Keep the lexically smaller of best and candidate in best (sort -u |
        !! head -1 over candidate directories). Empty best is replaced.
        character(len=*), intent(inout) :: best
        character(len=*), intent(in) :: candidate

        if (len_trim(best) == 0 .or. trim(candidate) < trim(best)) &
            best = trim(candidate)
    end subroutine keep_smaller

    logical function basename_eq(path, name) result(yes)
        !! True if the basename of path equals name exactly.
        character(len=*), intent(in) :: path, name

        integer :: slash

        slash = index(trim(path), '/', back=.true.)
        yes = trim(path(slash + 1:)) == trim(name)
    end function basename_eq

    subroutine collect_gfortran_dirs(cc_file, project_dir, dirs, n_dirs)
        !! Scan compile_commands.json for build/gfortran_[A-Za-z0-9_]* substrings
        !! and emit unique <project_dir>/<match> directories.
        character(len=*), intent(in) :: cc_file, project_dir
        character(len=*), allocatable, intent(inout) :: dirs(:)
        integer, intent(out) :: n_dirs

        character(len=4096) :: line
        character(len=512) :: match, full
        integer :: u, iostat, pos, n, e, k, j
        logical :: dup
        character(len=*), parameter :: pat = 'build/gfortran_'

        n_dirs = 0
        open (newunit=u, file=trim(cc_file), status='old', iostat=iostat)
        if (iostat /= 0) return

        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            n = len_trim(line)
            pos = 1
            do
                if (pos > n) exit
                k = index(line(pos:n), pat)
                if (k == 0) exit
                k = pos + k - 1
                e = k + len(pat)
                do while (e <= n)
                    if (is_alnum_us(line(e:e))) then
                        e = e + 1
                    else
                        exit
                    end if
                end do
                match = line(k:e - 1)
                full = trim(project_dir)//'/'//trim(match)
                dup = .false.
                do j = 1, n_dirs
                    if (trim(dirs(j)) == trim(full)) then
                        dup = .true.
                        exit
                    end if
                end do
                if (.not. dup) then
                    n_dirs = n_dirs + 1
                    call reserve(dirs, n_dirs)
                    dirs(n_dirs) = full
                end if
                pos = e
            end do
        end do
        close (u)
    end subroutine collect_gfortran_dirs

    logical function is_alnum_us(ch) result(yes)
        character(len=1), intent(in) :: ch

        yes = (ch >= 'A' .and. ch <= 'Z') .or. (ch >= 'a' .and. ch <= 'z') .or. &
            (ch >= '0' .and. ch <= '9') .or. ch == '_'
    end function is_alnum_us

    subroutine collect_dep_keys_source_order(units, n_units, dag, source_path, &
            mod_keys, ext_names, ext_keys, n_ext, &
            dep_keys, n_dep_keys)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units, n_ext
        character(len=*), intent(in) :: source_path
        type(dag_t), intent(in) :: dag
        character(len=HASH_LEN), intent(in) :: mod_keys(:)
        character(len=MAX_NAME), intent(in) :: ext_names(:)
        character(len=HASH_LEN), intent(in) :: ext_keys(:)
        character(len=HASH_LEN), allocatable, intent(out) :: dep_keys(:)
        integer, intent(out) :: n_dep_keys

        integer :: i, j, k, dep_id

        n_dep_keys = 0
        do i = 1, n_units
            if (trim(units(i)%filename) /= trim(source_path)) cycle

            allocate (dep_keys(max(1, units(i)%n_deps)))
            dep_keys = ''
            do j = 1, units(i)%n_deps
                if (scan_provides_name(units(i), units(i)%deps(j))) cycle
                dep_id = dag_find_source_provider(units, n_units, dag, units(i)%deps(j))
                if (dep_id > 0) then
                    if (len_trim(mod_keys(dep_id)) == 0) cycle
                    n_dep_keys = n_dep_keys + 1
                    dep_keys(n_dep_keys) = mod_keys(dep_id)
                else
                    do k = 1, n_ext
                        if (trim(ext_names(k)) == trim(units(i)%deps(j))) then
                            n_dep_keys = n_dep_keys + 1
                            dep_keys(n_dep_keys) = ext_keys(k)
                            exit
                        end if
                    end do
                end if
            end do
            return
        end do
        allocate (dep_keys(1))
        dep_keys = ''
    end subroutine collect_dep_keys_source_order

    subroutine fo_check_run(dir, res)
        character(len=*), intent(in) :: dir
        type(check_result_t), intent(out) :: res

        type(dag_t) :: dag
        integer, allocatable :: changed_ids(:), affected_ids(:)
        integer :: n_changed, n_affected
        integer :: n_cached, ierr, exitcode
        real(real64) :: t0, t1
        character(len=512) :: build_log, test_log
        character(len=512) :: no_project
        character(len=512) :: project_dir
        integer :: n_run
        type(backend_t) :: b

        t0 = wall_time_seconds()

        b = detect_backend(dir)
        project_dir = b%project_dir
        if (b%kind == BACKEND_NONE) then
            no_project = 'no fpm.toml or CMakeLists.txt found'
            no_project = trim(no_project)//' in directory or parents: '//trim(dir)
            call set_failure(res, 'project', '', no_project, &
                'run fo from a project directory', &
                'fo check', '')
            t1 = wall_time_seconds()
            res%elapsed = real(t1 - t0)
            return
        end if

        call fo_changed_modules(trim(project_dir), dag, changed_ids, &
            n_changed, affected_ids, n_affected, n_cached, &
            ierr, res%n_in_cycle)
        if (ierr /= 0) then
            call set_failure(res, 'scan', '', 'scan or dag failed', &
                'check source parsing and module cycles', &
                'fo changed', '')
            t1 = wall_time_seconds()
            res%elapsed = real(t1 - t0)
            return
        end if

        res%n_modules = dag%n_nodes
        res%n_cached = n_cached
        res%n_changed = n_changed
        res%n_affected = n_affected

        call make_tmpfile('fo-build', build_log)
        call backend_build(b, exitcode, log_file=build_log)
        if (exitcode /= 0) then
            call summarize_backend_failure('build', build_log, 'fo build', res)
            t1 = wall_time_seconds()
            res%elapsed = real(t1 - t0)
            return
        end if
        call delete_tmpfile(build_log)
        res%build_ok = .true.

        ! The project model maps the Git delta (the selection of
        ! `fo test --only-changed`) to the affected cases.
        call make_tmpfile('fo-test', test_log)
        call project_run_affected(b, '', .false., test_log, exitcode, n_run)
        if (n_run /= 0 .or. exitcode == 0) res%n_tests_selected = n_run
        if (n_run == 0 .and. exitcode == 0) then
            call delete_tmpfile(test_log)
            res%tests_ok = .true.
            res%hint = 'no tests selected by the Git delta; '// &
                'run fo test for the default suite'
            res%rerun = 'fo test'
        else
            res%tests_ok = (exitcode == 0)
            call parse_test_log(test_log, res%test_results, res%n_test_results)
            if (.not. res%tests_ok) then
                call summarize_backend_failure('test', test_log, 'fo test', res)
            else
                call reconcile_test_outcome(res, test_log)
                if (res%tests_ok) call delete_tmpfile(test_log)
            end if
        end if
        if (res%tests_ok) then
            call check_changed(trim(project_dir), res%findings, res%not_checked)
            if (size(res%findings) > 0) call report_findings(res)
        end if

        t1 = wall_time_seconds()
        res%elapsed = real(t1 - t0)
    end subroutine fo_check_run

    subroutine report_findings(res)
        type(check_result_t), intent(inout) :: res
        character(len=16) :: digits

        write (digits, '(i0)') size(res%findings)
        associate (first => res%findings(1))
            call set_failure(res, 'lint', '', trim(digits)//' finding(s) in changed files, first: '// &
                first%reason, 'fo lint has all findings', 'fo lint', '')
            res%diag_file = first%file
            res%diag_line = first%line
            res%diag_column = first%column
        end associate
    end subroutine report_findings

    subroutine reconcile_test_outcome(res, log_file)
        !! The runner exit code and the summary lines the suites print are two
        !! derivations of the same fact, and fo reports both. When they
        !! disagree neither is trustworthy: a suite that swallows its own
        !! failures exits zero exactly like a suite that passed. Report the
        !! disagreement as a test failure instead of letting the optimistic
        !! source decide, so tests_ok, the per-suite status and the exit status
        !! fo derives from them can never contradict one another.
        !! Only called on a zero exit; a nonzero exit already reports failure,
        !! which is the safe direction whatever the printed summary says.
        type(check_result_t), intent(inout) :: res
        character(len=*), intent(in) :: log_file

        integer :: i, n_suites, n_assertions, max_name_len
        character(len=32) :: suites_str, assertions_str

        n_suites = 0
        n_assertions = 0
        res%n_failed_tests = 0
        if (allocated(res%failed_tests)) deallocate (res%failed_tests)
        max_name_len = 1
        do i = 1, res%n_test_results
            max_name_len = max(max_name_len, len(res%test_results(i)%name))
        end do
        allocate (character(len=max_name_len) :: res%failed_tests(res%n_test_results))
        do i = 1, res%n_test_results
            if (trim(res%test_results(i)%status) /= 'fail') cycle
            n_suites = n_suites + 1
            n_assertions = n_assertions + res%test_results(i)%n_fail
            res%n_failed_tests = res%n_failed_tests + 1
            res%failed_tests(res%n_failed_tests) = res%test_results(i)%name
        end do
        if (n_suites == 0) return

        res%tests_ok = .false.
        write (suites_str, '(i0)') n_suites
        write (assertions_str, '(i0)') n_assertions
        call set_failure(res, 'test', trim(res%failed_tests(1)), &
            'test runner exited 0 but '//trim(suites_str)// &
            ' suite(s) reported '//trim(assertions_str)//' failing tests', &
            'a suite reports failures without failing: make it exit nonzero, '// &
            'or stop printing failures it does not count', &
            'fo test', log_file)
    end subroutine reconcile_test_outcome

    subroutine summarize_backend_failure(stage, log_file, rerun, res)
        character(len=*), intent(in) :: stage, log_file, rerun
        type(check_result_t), intent(inout) :: res

        type(diagnostic_t) :: diag

        call diagnostic_from_log(stage, log_file, rerun, diag)
        if (trim(stage) == 'test') then
            call collect_failed_test_names(log_file, res%failed_tests, &
                res%n_failed_tests)
            ! A signal exit reported by the target executable is a target
            ! failure, not a crash of fo's test runner.  Keep the per-target
            ! diagnostic and its actionable crash hint; only classify a crash
            ! without a target-status line as a runner failure.
            if (is_runner_crash(diag%message) .and. &
                .not. (index(diag%message, 'fo: test target ') > 0 .and. &
                index(diag%message, ' returned exit code') > 0)) &
                diag%hint = 'runner crash (not a test failure); check fpm/OpenMP'
        end if
        call set_failure(res, stage, diag%target, diag%message, &
            diag%hint, diag%rerun, log_file)
        res%diag_file = diag%file
        res%diag_line = diag%line
        res%diag_column = diag%column
        if (trim(rerun) == 'fo test') then
            res%error_msg = trim(res%error_msg)// &
                '; slow: make timed-out tests faster or name them *_slow'
            res%error_msg = trim(res%error_msg)// &
                '; use fo test --all for the slow suite'
        end if
    end subroutine summarize_backend_failure

    subroutine set_failure(res, stage, target, summary, hint, rerun, log_path)
        type(check_result_t), intent(inout) :: res
        character(len=*), intent(in) :: stage, target, summary, hint
        character(len=*), intent(in) :: rerun, log_path

        res%stage = stage
        res%target = target
        res%summary = summary
        res%hint = hint
        res%rerun = rerun
        res%log_path = log_path
        res%error_msg = trim(stage)//' failed: '//trim(res%summary)
        if (len_trim(res%log_path) > 0) then
            res%error_msg = trim(res%error_msg)//'; log: '//trim(res%log_path)
        end if
        if (len_trim(res%rerun) > 0) then
            res%error_msg = trim(res%error_msg)//'; rerun: '//trim(res%rerun)
        end if
    end subroutine set_failure

    subroutine parse_test_log(log_file, results, n_results)
        character(len=*), intent(in) :: log_file
        type(test_result_t), allocatable, intent(out) :: results(:)
        integer, intent(out) :: n_results

        character(len=:), allocatable :: line, name
        type(test_result_t), allocatable :: grown(:)
        integer :: u, iostat, io, colon_pos, pass_pos, fail_pos, comma_pos
        integer :: n_pass, n_fail

        n_results = 0
        allocate (results(64))
        open (newunit=u, file=log_file, status='old', iostat=iostat)
        if (iostat /= 0) return

        do
            call read_logical_line(u, line, iostat)
            if (iostat /= 0) exit
            colon_pos = index(line, ': ')
            if (colon_pos < 2) cycle
            name = line(1:colon_pos - 1)
            if (len_trim(name) == 0) cycle
            line = adjustl(line(colon_pos + 2:))
            pass_pos = index(line, ' pass')
            fail_pos = index(line, ' fail')
            comma_pos = index(line, ',')
            if (pass_pos < 2 .or. fail_pos < 2 .or. &
                comma_pos < 2 .or. comma_pos >= fail_pos) cycle
            read (line(1:pass_pos - 1), *, iostat=io) n_pass
            if (io /= 0) cycle
            read (line(comma_pos + 1:fail_pos - 1), *, iostat=io) n_fail
            if (io /= 0) cycle
            if (n_results == size(results)) then
                allocate (grown(2*size(results)))
                grown(:n_results) = results
                call move_alloc(grown, results)
            end if
            n_results = n_results + 1
            results(n_results)%name = trim(name)
            results(n_results)%n_pass = n_pass
            results(n_results)%n_fail = n_fail
            if (n_fail == 0) then
                results(n_results)%status = 'pass'
            else
                results(n_results)%status = 'fail'
            end if
        end do
        close (u)
    end subroutine parse_test_log

    subroutine collect_failed_test_names(log_file, names, n_names)
        !! Scan a test log for every failing target, not just the first. The runner
        !! appends one 'fo: test target <name> ...' line per failure (normal exit,
        !! crash, or timeout); collect each distinct name so the report lists the
        !! full set. A single failing target then never hides the others, which is
        !! what otherwise pushes a user to run the raw binaries (and get stale ones).
        character(len=*), intent(in) :: log_file
        character(len=:), allocatable, intent(out) :: names(:)
        integer, intent(out) :: n_names

        character(len=*), parameter :: pfx = 'fo: test target '
        character(len=:), allocatable :: line, nm, grown(:)
        integer :: u, ios, p, q, j, capacity
        logical :: seen

        n_names = 0
        allocate (character(len=1) :: names(64))
        open (newunit=u, file=trim(log_file), status='old', iostat=ios)
        if (ios /= 0) return
        do
            call read_logical_line(u, line, ios)
            if (ios /= 0) exit
            p = index(line, pfx)
            if (p == 0) cycle
            p = p + len(pfx)
            q = index(line(p:), ' ')
            if (q <= 1) cycle
            nm = line(p:p + q - 2)
            seen = .false.
            do j = 1, n_names
                if (trim(names(j)) == trim(nm)) seen = .true.
            end do
            if (.not. seen) then
                capacity = size(names)
                if (n_names == capacity) capacity = 2*capacity
                if (capacity /= size(names) .or. len(nm) > len(names)) then
                    allocate (character(len=max(len(names), len(nm))) :: &
                        grown(capacity))
                    if (n_names > 0) grown(:n_names) = names(:n_names)
                    call move_alloc(grown, names)
                end if
                n_names = n_names + 1
                names(n_names) = nm
            end if
        end do
        close (u)
    end subroutine collect_failed_test_names

    subroutine detect_compiler(compiler)
        character(len=*), intent(out) :: compiler

        character(len=256) :: line
        character(len=512) :: tmpfile
        character(len=:), allocatable :: packed
        integer :: u, iostat, n_args, exitcode

        compiler = 'unknown'
        call make_tmpfile('fo_compiler_version', tmpfile)
        n_args = 0
        call argv_push(packed, n_args, 'gfortran')
        call argv_push(packed, n_args, '--version')
        call process_run_argv_logged('', packed, n_args, trim(tmpfile), .false., &
            120, exitcode)

        open (newunit=u, file=tmpfile, status='old', iostat=iostat)
        if (iostat == 0) then
            read (u, '(a)', iostat=iostat) line
            if (iostat == 0) compiler = trim(line)
            close (u)
        end if
        call delete_tmpfile(tmpfile)
    end subroutine detect_compiler

    subroutine find_project_dir(dir, project_dir)
        character(len=*), intent(in) :: dir
        character(len=*), intent(out) :: project_dir

        type(backend_t) :: b

        b = detect_backend(dir)
        project_dir = b%project_dir
    end subroutine find_project_dir

end module fo_check
