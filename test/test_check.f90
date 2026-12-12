program test_check
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_check, only: check_result_t, fo_check_run, &
        should_report_frontend_diagnostics, collect_failed_test_names
    use fo_check_output, only: check_result_compact_json, &
        check_result_full_json
    use fo_commands, only: command_check
    use fo_diagnostics, only: diagnostic_t, diagnostic_from_log, &
        array_temporary_warnings_from_log, BUILD_FAILED_LINE
    use fo_exec_service, only: run_queue_t => exec_queue_t, RUN_IDLE, RUN_RUNNING, &
        RUN_RERUN_PENDING, RUN_FINISHED
    use fo_capabilities, only: capabilities_t, detect_capabilities, &
        capabilities_text, capabilities_json
    use fo_fmt, only: fmt_sources, FMT_SELECT_ALL, FMT_SELECT_FILES, &
        FMT_SELECT_CHANGED
    use fo_cache, only: cache_store_root
    use fo_fs, only: fs_make_dir, fs_remove_tree, fs_remove_file, fs_collect_files
    use fo_test_harness, only: run_git
    use fo_util, only: make_tmpfile
    use fo_test_results, only: test_result_entry_t, parse_test_results, &
        format_test_results_text, MAX_TEST_RESULTS_ENTRIES
    implicit none

    character(len=1), parameter :: no_files(0) = [character(len=1) ::]
    integer :: n_pass, n_fail

    n_pass = 0
    n_fail = 0

    call test_check_from_child_reports_backend_error()
    call test_check_reports_test_failure_advice()
    call test_check_reports_clean_selection_without_test_pass()
    call test_check_keeps_child_crash_as_target_failure()
    call test_check_rejects_zero_exit_with_failing_summary()
    call test_frontend_diagnostics_only_enrich_compiler_failure()
    call test_check_result_compact_json_success()
    call test_check_result_compact_json_failure()
    call test_check_result_full_json_diagnostics()
    call test_diagnostic_timeout_hint()
    call test_diagnostic_crash_hint()
    call test_diagnostic_build_failure_in_test_log()
    call test_diagnostic_unknown_line()
    call test_array_temporary_warning_log()
    call test_run_queue_coalesces_requests()
    call test_run_queue_single_returns_idle()
    call test_run_queue_failed_then_pending()
    call test_run_queue_invalid_root()
    call test_capabilities_detect()
    call test_capabilities_text_output()
    call test_capabilities_json_output()
    call test_capabilities_unknown_compiler()
    call test_full_json_includes_capabilities()
    call test_fmt_check_caches_success()
    call test_fmt_check_skips_skbuild_tree()
    call test_fmt_check_uses_fprettify_config()
    call test_fmt_check_files_limits_scope()
    call test_fmt_files_limits_scope()
    call test_fmt_check_changed_uses_git_dirty_files()
    call test_compact_json_includes_test_results()
    call test_full_json_includes_test_results()
    call test_test_results_parse()
    call test_padded_ctest_results_parse()
    call test_results_beyond_initial_capacity()
    call test_failure_stdout_shown()
    call test_failed_names_beyond_initial_capacity()

    write (output_unit, '(a,i0,a,i0,a)') 'check: ', n_pass, ' pass, ', n_fail, ' fail'
    if (n_fail > 0) stop 1

contains

    subroutine test_frontend_diagnostics_only_enrich_compiler_failure()
        type(check_result_t) :: res

        res%stage = 'project'
        res%build_ok = .false.
        call assert(.not. should_report_frontend_diagnostics(res), &
            'frontend does not obscure a missing project backend')

        res%stage = 'build'
        res%build_ok = .true.
        call assert(.not. should_report_frontend_diagnostics(res), &
            'frontend does not override a successful compiler build')

        res%stage = 'build'
        res%build_ok = .false.
        call assert(should_report_frontend_diagnostics(res), &
            'frontend enriches an actual compiler build failure')

        res%stage = 'test'
        res%build_ok = .true.
        call assert(.not. should_report_frontend_diagnostics(res), &
            'frontend does not obscure a test failure')
    end subroutine test_frontend_diagnostics_only_enrich_compiler_failure

    subroutine test_array_temporary_warning_log()
        type(diagnostic_t) :: warnings(4)
        character(len=512) :: log_path
        integer :: n_warnings, u

        call make_tmp_path('fo_array_temporary_warning_log', log_path)
        open (newunit=u, file=trim(log_path), status='replace')
        write (u, '(a)') '/work/a.f90:12:9:'
        write (u, '(a)') 'Warning: Creating array temporary at (1) '// &
            '[-Warray-temporaries]'
        write (u, '(a)') '/work/b.f90:20:3:'
        write (u, '(a)') 'Warning: Unused variable x [-Wunused-variable]'
        write (u, '(a)') '/work/c.F90:31:7:'
        write (u, '(a)') 'Warning: Creating array temporary at (1) '// &
            '[-Warray-temporaries]'
        close (u)

        call array_temporary_warnings_from_log(log_path, warnings, n_warnings)
        call assert(n_warnings == 2, &
            'array-temporary parser ignores unrelated warnings')
        call assert(trim(warnings(1)%file) == '/work/a.f90' &
            .and. warnings(1)%line == 12 .and. warnings(1)%column == 9, &
            'array-temporary parser preserves first source location')
        call assert(trim(warnings(2)%file) == '/work/c.F90' &
            .and. warnings(2)%line == 31 .and. warnings(2)%column == 7, &
            'array-temporary parser preserves later source location')
        call fs_remove_file(trim(log_path))
    end subroutine test_array_temporary_warning_log

    subroutine assert(cond, msg)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: msg

        if (cond) then
            n_pass = n_pass + 1
        else
            n_fail = n_fail + 1
            write (error_unit, '(a,a)') 'FAIL: ', msg
        end if
    end subroutine assert

    subroutine test_check_from_child_reports_backend_error()
        type(check_result_t) :: res
        character(len=512) :: project_dir

        call make_tmp_path('fo_bad_project', project_dir)
        call make_bad_project(project_dir)
        call fo_check_run(trim(project_dir)//'/src/nested', res)

        call assert(.not. res%build_ok, 'bad project build fails')
        call assert( &
            index(res%error_msg, 'Fatal Error:') > 0 .or. &
            index(res%error_msg, 'Error:') > 0, &
            'error summary includes compiler line')
        call assert(index(res%error_msg, 'log: ') > 0 .and. &
            index(res%error_msg, 'fo-build-') > 0, &
            'error summary includes build log')
        call assert(index(res%error_msg, 'rerun: fo build') > 0, &
            'error summary includes rerun command')
        call assert(res%diag_line > 0 .and. res%diag_column > 0, &
            'build diagnostic includes numeric location')
        call assert(index(res%diag_file, 'src/broken.f90') > 0, &
            'build diagnostic includes source file')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_check_from_child_reports_backend_error

    subroutine test_check_reports_test_failure_advice()
        type(check_result_t) :: res
        character(len=512) :: project_dir

        call make_tmp_path('fo_failing_test_project', project_dir)
        call make_failing_test_project(project_dir)
        call fo_check_run(trim(project_dir)//'/test', res)

        call assert(res%build_ok, 'failing-test project builds')
        call assert(.not. res%tests_ok, 'failing-test project tests fail')
        call assert(index(res%error_msg, 'rerun: fo test') > 0, &
            'test error summary includes rerun command')
        call assert(index(res%error_msg, 'timed-out tests faster') > 0 .and. &
            index(res%error_msg, '*_slow') > 0, &
            'test error summary includes slow-test advice')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_check_reports_test_failure_advice

    subroutine test_check_reports_clean_selection_without_test_pass()
        type(check_result_t) :: res
        character(len=512) :: project_dir
        character(len=64) :: init_args(2), config_args(3), add_args(4), commit_args(4)
        character(len=:), allocatable :: line, text, err_text
        integer :: exitcode

        call make_tmp_path('fo_clean_check_project', project_dir)
        call make_failing_test_project(project_dir)
        init_args = [character(len=64) :: 'init', '-q']
        call git_in(project_dir, init_args)
        config_args = [character(len=64) :: 'config', 'user.email', 'fo@example.invalid']
        call git_in(project_dir, config_args)
        config_args = [character(len=64) :: 'config', 'user.name', 'fo-test']
        call git_in(project_dir, config_args)
        config_args = [character(len=64) :: 'config', 'commit.gpgsign', 'false']
        call git_in(project_dir, config_args)
        add_args = [character(len=64) :: 'add', 'fpm.toml', &
            'src/ok.f90', 'test/test_fail.f90']
        call git_in(project_dir, add_args)
        commit_args = [character(len=64) :: 'commit', '-q', '-m', 'init']
        call git_in(project_dir, commit_args)

        call fo_check_run(project_dir, res)
        call assert(res%build_ok .and. res%tests_ok, &
            'clean affected check succeeds without running the failing test')
        call assert(res%n_tests_selected == 0, &
            'clean affected check reports zero selected cases')
        call assert(res%n_test_results == 0, &
            'clean affected check has no fabricated test results')
        call assert(trim(res%rerun) == 'fo test', &
            'empty affected check advises an explicit default-suite run')
        line = check_result_compact_json(res)
        call assert(index(line, '"summary":"build passed; no affected tests ran"') > 0, &
            'compact clean summary does not claim tests passed')
        call assert(index(line, '"tests_selected":0') > 0, &
            'compact clean summary includes the zero selection')
        line = check_result_full_json(res, '')
        call assert(index(line, '"summary":"build passed; no affected tests ran"') > 0, &
            'full clean summary does not claim tests passed')
        call assert(index(line, '"tests_selected":0') > 0, &
            'full clean summary includes the zero selection')
        call command_check(project_dir, 0, .true., text, err_text, exitcode)
        call assert(exitcode == 0, 'text check keeps successful empty selection')
        call assert(index(text, 'Tests: not run (0 affected;') > 0, &
            'text clean summary says no tests ran')
        call assert(index(text, 'run fo test for the default suite') > 0, &
            'text clean summary explains how to run the default suite')
        call fs_remove_tree(project_dir)
    end subroutine test_check_reports_clean_selection_without_test_pass

    subroutine test_check_keeps_child_crash_as_target_failure()
        !! A child can exit with a signal-shaped status while fo itself is
        !! healthy.  The report must retain that target failure and must not
        !! relabel it as a runner crash or turn it into a pass.
        type(check_result_t) :: res
        character(len=512) :: project_dir

        call make_tmp_path('fo_child_crash_project', project_dir)
        call make_child_crash_test_project(project_dir)
        call fo_check_run(trim(project_dir)//'/test', res)

        call assert(res%build_ok, 'child-crash project builds')
        call assert(.not. res%tests_ok, 'child crash remains a target failure')
        call assert(res%n_failed_tests == 1 .and. &
            trim(res%failed_tests(1)) == 'test_child_crash', &
            'child-crash report keeps the failing target name')
        call assert(index(res%hint, 'test crashed') > 0, &
            'child-crash report gives target crash advice')
        call assert(index(res%hint, 'runner crash') == 0, &
            'child-crash report does not blame the fo runner')

        call remove_dir(project_dir)
    end subroutine test_check_keeps_child_crash_as_target_failure

    subroutine test_check_rejects_zero_exit_with_failing_summary()
        !! A suite that exits 0 while printing a nonzero fail count leaves fo's
        !! two sources of truth disagreeing. The reported result must never be
        !! self-contradictory: tests_ok, the per-suite status, and the exit
        !! status fo derives from them all have to say the same thing.
        type(check_result_t) :: res
        character(len=512) :: project_dir
        character(len=:), allocatable :: line
        integer :: i, n_failing_suites

        call make_tmp_path('fo_lying_test_project', project_dir)
        call make_lying_test_project(project_dir)
        call fo_check_run(trim(project_dir)//'/test', res)

        call assert(res%build_ok, 'lying-test project builds')
        n_failing_suites = 0
        do i = 1, res%n_test_results
            if (trim(res%test_results(i)%status) == 'fail') then
                n_failing_suites = n_failing_suites + 1
            end if
        end do
        call assert(n_failing_suites == 301, &
            'parsed summary retains all 301 failing suites beyond 64')
        call assert(res%n_failed_tests == 301, 'every failing suite remains visible')
        call assert(trim(res%failed_tests(301)) == 'late_suite_300', &
            'late failing suite keeps its exact name')
        call assert(.not. res%tests_ok, &
            'zero exit with a failing parsed summary is not a pass')
        call assert(index(res%error_msg, 'exit') > 0, &
            'contradiction is explained in the error summary')

        line = check_result_compact_json(res)
        call assert(index(line, '"ok":false') > 0, &
            'json status agrees with the failing suite status')
        call assert(index(line, '"status":"fail"') > 0, &
            'json keeps the failing suite status')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_check_rejects_zero_exit_with_failing_summary

    subroutine make_lying_test_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call fs_remove_tree(trim(project_dir))
        call fs_make_dir(trim(project_dir)//'/src')
        call fs_make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_lying_test_project"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/ok.f90', &
            status='replace')
        write (u, '(a)') 'module ok'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module ok'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_lying.f90', &
            status='replace')
        write (u, '(a)') 'program test_lying'
        write (u, '(a)') 'use ok, only: noop'
        write (u, '(a)') 'integer :: i'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') "print '(a)', 'lying: 3 pass, 2 fail'"
        write (u, '(a)') 'do i = 1, 300'
        write (u, '(a)') "write (*, '(a,i0,a)') 'late_suite_', i, ': 0 pass, 1 fail'"
        write (u, '(a)') 'end do'
        write (u, '(a)') 'if (command_argument_count() < 0) stop 1'
        write (u, '(a)') 'end program test_lying'
        close (u)
    end subroutine make_lying_test_project

    subroutine test_check_result_compact_json_success()
        type(check_result_t) :: res
        character(len=8192) :: line

        res%build_ok = .true.
        res%tests_ok = .true.
        res%n_tests_selected = 1
        res%elapsed = 0.125
        res%stage = 'done'

        line = check_result_compact_json(res)

        call assert(index(line, '"ok":true') > 0, &
            'compact success includes ok')
        call assert(index(line, '"stage":"done"') > 0, &
            'compact success includes stage')
        call assert(index(line, '"target"') > 6, &
            'compact success includes target')
        call assert(index(line, '"summary":"build and tests passed"') > 0, &
            'compact success includes summary')
        call assert(index(line, '"tests_selected":1') > 0, &
            'compact success includes selected test count')
        call assert(index(line, '"hint"') > 1, &
            'compact success includes hint key')
        call assert(index(line, '"rerun"') > 7, &
            'compact success includes rerun')
        call assert(index(line, '"log_path"') > 6, &
            'compact success includes log_path')
        call assert(index(line, '"elapsed_s":0.125') > 0, &
            'compact success includes numeric elapsed_s')
        call assert(len_trim(line) < 8192, 'compact success stays bounded')
    end subroutine test_check_result_compact_json_success

    subroutine test_check_result_compact_json_failure()
        type(check_result_t) :: res
        character(len=8192) :: line

        res%build_ok = .true.
        res%tests_ok = .false.
        res%stage = 'test'
        res%target = 'test_x'
        res%summary = 'test_x returned "bad" '//achar(92)//'path'
        res%hint = 'make this test faster or mark it slow'
        res%rerun = 'fo test test_x'
        res%log_path = '/tmp/fo-test.log'
        res%elapsed = 0.5
        allocate (character(len=8) :: res%failed_tests(2))
        res%n_failed_tests = 2
        res%failed_tests(1) = 'test_x'
        res%failed_tests(2) = 'test_y'

        line = check_result_compact_json(res)

        call assert(index(line, '"ok":false') > 0, &
            'compact failure includes ok false')
        call assert(index(line, '"stage":"test"') > 0, &
            'compact failure includes stage')
        call assert(index(line, '"target":"test_x"') > 0, &
            'compact failure includes target')
        call assert(index(line, 'test_x returned '//achar(92)//'"bad'// &
            achar(92)//'" '//achar(92)//achar(92)//'path') > 0, &
            'compact failure escapes diagnostic text')
        call assert(index(line, '"hint":"make this test faster or mark it slow"') > 0, &
            'compact failure includes hint')
        call assert(index(line, '"rerun":"fo test test_x"') > 0, &
            'compact failure includes rerun')
        call assert(index(line, '"log_path":"/tmp/fo-test.log"') > 0, &
            'compact failure includes log path')
        call assert(index(line, '"elapsed_s":0.500') > 0, &
            'compact failure includes numeric elapsed_s')
        call assert(index(line, '"failed_tests":["test_x","test_y"]') > 0, &
            'compact failure includes every failing target')
        call assert(len_trim(line) < 8192, 'compact failure stays bounded')
    end subroutine test_check_result_compact_json_failure

    subroutine test_check_result_full_json_diagnostics()
        type(check_result_t) :: res
        character(len=16384) :: line

        res%build_ok = .false.
        res%tests_ok = .false.
        res%stage = 'build'
        res%summary = 'src/x.f90:12:5: Error: bad token'
        res%hint = 'fix the first compiler diagnostic, then rerun fo build'
        res%rerun = 'fo build'
        res%log_path = '/tmp/fo-build.log'
        res%diag_file = 'src/x.f90'
        res%diag_line = 12
        res%diag_column = 5
        res%elapsed = 0.75

        line = check_result_full_json(res, '')

        call assert(index(line, '"ok":false') > 0, &
            'full json reports failed status')
        call assert(index(line, '"diagnostics":[{') > 0, &
            'full json includes diagnostics array')
        call assert(index(line, '"kind":"build"') > 0, &
            'full json diagnostic includes kind')
        call assert(index(line, '"file":"src/x.f90"') > 0, &
            'full json diagnostic includes file')
        call assert(index(line, '"line":12') > 0, &
            'full json diagnostic includes line')
        call assert(index(line, '"column":5') > 0, &
            'full json diagnostic includes column')
        call assert(index(line, '"log_path":"/tmp/fo-build.log"') > 0, &
            'full json includes log path')
    end subroutine test_check_result_full_json_diagnostics

    subroutine test_diagnostic_timeout_hint()
        type(diagnostic_t) :: diag
        character(len=512) :: log_path
        integer :: u

        call make_tmp_path('fo_timeout_log', log_path)
        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') 'Timeout: test_timeout exceeded 1.0 sec'
        close (u)

        call diagnostic_from_log('test', log_path, 'fo test', diag)

        call assert(index(diag%hint, '*_slow') > 0, &
            'timeout diagnostic suggests slow test')
        call assert(trim(diag%rerun) == 'fo test test_timeout', &
            'timeout diagnostic includes target rerun')

        call fs_remove_file(trim(log_path))
    end subroutine test_diagnostic_timeout_hint

    subroutine test_diagnostic_crash_hint()
        !! A 128+signal exit (crash) gets a memory-bug hint, not "make it slow".
        type(diagnostic_t) :: diag
        character(len=512) :: log_path
        integer :: u

        call make_tmp_path('fo_crash_log', log_path)
        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') 'fo: test target test_seg returned exit code 139'// &
            ' (crashed: SIGSEGV)'
        close (u)

        call diagnostic_from_log('test', log_path, 'fo test', diag)

        call assert(index(diag%hint, 'crashed') > 0, &
            'crash diagnostic hint mentions a crash')
        call assert(index(diag%hint, 'stack') > 0 .or. &
            index(diag%hint, 'memory') > 0, &
            'crash hint points at memory/stack causes')
        call assert(index(diag%hint, '*_slow') == 0, &
            'crash hint does not suggest the slow-test fix')
        call assert(trim(diag%rerun) == 'fo test test_seg', &
            'crash diagnostic includes target rerun')

        call fs_remove_file(trim(log_path))
    end subroutine test_diagnostic_crash_hint

    subroutine test_diagnostic_build_failure_in_test_log()
        !! A test log whose build failed names the failed Ninja step and a
        !! build hint; a plain test failure gets no timing hint either.
        type(diagnostic_t) :: diag
        character(len=512) :: log_path
        integer :: u

        call make_tmp_path('fo_build_in_test_log', log_path)
        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') 'FAILED: [code=1] lib/CMakeFiles/core.dir/blas.c.o '
        write (u, '(a)') 'ccache: error: failed to create temporary file'
        write (u, '(a)') 'ninja: build stopped: subcommand failed.'
        write (u, '(a)') BUILD_FAILED_LINE
        close (u)
        call diagnostic_from_log('test', log_path, 'fo test', diag)
        call assert(trim(diag%kind) == 'build', 'build failure in a test log is a build')
        call assert(trim(diag%target) == 'lib/CMakeFiles/core.dir/blas.c.o', &
            'build failure names the failed Ninja step')
        call assert(index(diag%hint, 'faster') == 0 .and. &
            index(diag%hint, 'slow') == 0, 'build failure gets no timing hint')

        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') 'fo: test target test_x returned exit code 1'
        close (u)
        call diagnostic_from_log('test', log_path, 'fo test', diag)
        call assert(trim(diag%kind) == 'test', 'a failed test stays a test failure')
        call assert(index(diag%hint, 'faster') == 0 .and. &
            index(diag%hint, 'slow') == 0, 'a failed test without timeout gets no timing hint')

        ! A build that failed without a compiler line (here a refused cache
        ! store) reports its cause, not the run's wall-time record.
        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') 'fo: could not record validated archive action (store status 5) in cache /c'
        write (u, '(a)') BUILD_FAILED_LINE
        write (u, '(a)') ''
        write (u, '(a)') 'TEST_WALL 9.71'
        close (u)
        call diagnostic_from_log('test', log_path, 'fo test', diag)
        call assert(index(diag%message, 'could not record validated archive action') > 0, &
            'a build failure without compiler line names its cause, not TEST_WALL')
        call fs_remove_file(trim(log_path))
    end subroutine test_diagnostic_build_failure_in_test_log

    subroutine test_diagnostic_unknown_line()
        type(diagnostic_t) :: diag
        character(len=512) :: log_path
        integer :: u

        call make_tmp_path('fo_unknown_log', log_path)
        open (newunit=u, file=log_path, status='replace')
        write (u, '(a)') repeat('x', 900)
        close (u)

        call diagnostic_from_log('backend', log_path, 'fo check', diag)

        call assert(trim(diag%kind) == 'backend', &
            'unknown diagnostic keeps backend kind')
        call assert(len_trim(diag%message) <= len(diag%message), &
            'unknown diagnostic stays bounded')
        call assert(len_trim(diag%message) > 0, &
            'unknown diagnostic keeps fallback line')

        call fs_remove_file(trim(log_path))
    end subroutine test_diagnostic_unknown_line

    subroutine test_run_queue_coalesces_requests()
        type(run_queue_t) :: queue
        character(len=512) :: root_a, root_b, root_c
        integer :: ierr

        call make_tmp_path('fo_queue_a', root_a)
        call make_tmp_path('fo_queue_b', root_b)
        call make_tmp_path('fo_queue_c', root_c)
        call make_dir(root_a)
        call make_dir(root_b)
        call make_dir(root_c)

        call queue%request(root_a, 'check', ierr)
        call assert(ierr == 0, 'first queue request succeeds')
        call assert(queue%state == RUN_RUNNING, 'first queue request starts')
        call queue%request(root_b, 'json=compact', ierr)
        call queue%request(root_c, 'json=compact', ierr)

        call assert(queue%started == 1, &
            'active queue stores pending requests without extra start')
        call assert(queue%state == RUN_RERUN_PENDING, &
            'active queue enters rerun-pending state')
        call assert(queue%rerun_pending, 'active queue records pending rerun')
        call assert(trim(queue%pending_root) == trim(root_c), &
            'queue keeps newest pending root')
        call assert(trim(queue%pending_mode) == 'json=compact', &
            'queue keeps newest pending mode')

        call queue%finish(0)
        call assert(queue%started == 2, &
            'queue starts one rerun after active finish')
        call assert(queue%completed == 1, &
            'queue reports first completed run before rerun finishes')
        call assert(queue%last_state == RUN_FINISHED, &
            'queue records finished active run')
        call assert(queue%state == RUN_RUNNING, &
            'queue returns to running state for pending rerun')
        call assert(trim(queue%current_root) == trim(root_c), &
            'queue rerun uses newest root')
        call assert(.not. queue%rerun_pending, &
            'queue clears pending marker after rerun starts')

        call queue%finish(0)
        call assert(queue%state == RUN_IDLE, 'queue returns idle after rerun')
        call assert(queue%completed == 2, &
            'queue reports both completed runs')

        call remove_dir(root_a)
        call remove_dir(root_b)
        call remove_dir(root_c)
    end subroutine test_run_queue_coalesces_requests

    subroutine test_run_queue_single_returns_idle()
        type(run_queue_t) :: queue
        character(len=512) :: root
        integer :: ierr

        call make_tmp_path('fo_queue_single', root)
        call make_dir(root)

        call queue%request(root, 'check', ierr)
        call queue%finish(0)

        call assert(ierr == 0, 'single queue request succeeds')
        call assert(queue%state == RUN_IDLE, &
            'single completed request returns queue idle')
        call assert(queue%started == 1 .and. queue%completed == 1, &
            'single completed request records one run')

        call remove_dir(root)
    end subroutine test_run_queue_single_returns_idle

    subroutine test_run_queue_failed_then_pending()
        type(run_queue_t) :: queue
        character(len=512) :: root_a, root_b
        integer :: ierr

        call make_tmp_path('fo_queue_fail_a', root_a)
        call make_tmp_path('fo_queue_fail_b', root_b)
        call make_dir(root_a)
        call make_dir(root_b)

        call queue%request(root_a, 'check', ierr)
        call queue%request(root_b, 'json=compact', ierr)
        call queue%finish(1)

        call assert(queue%last_exitcode == 1, &
            'failed active queue run records exit code')
        call assert(queue%state == RUN_RUNNING, &
            'failed active queue run starts pending rerun')
        call assert(queue%started == 2, &
            'failed active queue run starts pending exactly once')
        call assert(trim(queue%current_root) == trim(root_b), &
            'failed active queue rerun uses pending root')

        call remove_dir(root_a)
        call remove_dir(root_b)
    end subroutine test_run_queue_failed_then_pending

    subroutine test_run_queue_invalid_root()
        type(run_queue_t) :: queue
        character(len=512) :: root
        integer :: ierr

        call make_tmp_path('fo_queue_missing', root)
        call queue%request(root, 'check', ierr)

        call assert(ierr /= 0, 'invalid queue root returns error')
        call assert(queue%state == RUN_IDLE, &
            'invalid queue root does not start run')
        call assert(queue%started == 0, &
            'invalid queue root keeps start count zero')
    end subroutine test_run_queue_invalid_root

    subroutine test_capabilities_detect()
        type(capabilities_t) :: cap

        call detect_capabilities(cap)
        call assert(len_trim(cap%compiler_id) > 0, &
            'capabilities detects compiler id')
        call assert(trim(cap%compiler_id) /= '', &
            'capabilities compiler id is not empty')
    end subroutine test_capabilities_detect

    subroutine test_capabilities_text_output()
        type(capabilities_t) :: cap
        character(len=2048) :: text

        cap%compiler_id = 'gfortran'
        cap%compiler_version = '15.1'
        cap%has_openmp = .true.
        cap%has_module_output_dir = .true.
        cap%has_depfile = .true.

        call capabilities_text(cap, text)
        call assert(index(text, 'compiler: gfortran 15.1') > 0, &
            'capabilities text includes compiler')
        call assert(index(text, 'openmp: yes') > 0, &
            'capabilities text includes openmp')
        call assert(index(text, 'module-output-dir: yes') > 0, &
            'capabilities text includes module-output-dir')
        call assert(index(text, 'depfile: yes') > 0, &
            'capabilities text includes depfile')
        call assert(index(text, 'fo-can-optimize:') > 0, &
            'capabilities text includes fo-can-optimize')
        call assert(index(text, 'compiler-limited:') > 0, &
            'capabilities text includes compiler-limited')
    end subroutine test_capabilities_text_output

    subroutine test_capabilities_json_output()
        type(capabilities_t) :: cap
        character(len=1024) :: json

        cap%compiler_id = 'gfortran'
        cap%compiler_version = '15.1'
        cap%has_openmp = .true.
        cap%has_module_output_dir = .true.
        cap%has_depfile = .false.

        call capabilities_json(cap, json)
        call assert(index(json, '"compiler":"gfortran"') > 0, &
            'capabilities json includes compiler')
        call assert(index(json, '"compiler_version":"15.1"') > 0, &
            'capabilities json includes version')
        call assert(index(json, '"openmp":true') > 0, &
            'capabilities json includes openmp')
        call assert(index(json, '"depfile":false') > 0, &
            'capabilities json includes depfile')
        call assert(index(json, '"fo_can_optimize":[') > 0, &
            'capabilities json includes fo_can_optimize array')
        call assert(index(json, '"compiler_limited":[') > 0, &
            'capabilities json includes compiler_limited array')
    end subroutine test_capabilities_json_output

    subroutine test_capabilities_unknown_compiler()
        type(capabilities_t) :: cap
        character(len=2048) :: text

        cap%compiler_id = 'unknown'
        cap%has_openmp = .false.
        cap%has_module_output_dir = .false.
        cap%has_depfile = .false.

        call capabilities_text(cap, text)
        call assert(index(text, 'compiler: unknown') > 0, &
            'unknown compiler does not crash capabilities text')
    end subroutine test_capabilities_unknown_compiler

    subroutine test_fmt_check_caches_success()
        character(len=512) :: project_dir, src_dir, output
        integer :: u, exitcode, before_count, after_first, after_second

        call make_tmp_path('fo_fmt_cache_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_cache_project"'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/lib.f90', status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') '    implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine noop()'
        write (u, '(a)') '    end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        before_count = count_fmt_markers()
        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)
        after_first = count_fmt_markers()
        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)
        after_second = count_fmt_markers()

        call assert(exitcode == 0, 'format cache fixture is formatted')
        call assert(after_first > before_count, &
            'format check stores success marker')
        call assert(after_second == after_first, &
            'format check reuses success marker')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_check_caches_success

    subroutine test_fmt_check_skips_skbuild_tree()
        character(len=512) :: project_dir, generated_dir, output
        integer :: u, exitcode

        call make_tmp_path('fo_fmt_skbuild_project', project_dir)
        generated_dir = trim(project_dir)//'/_skbuild/linux/src'
        call fs_make_dir(trim(generated_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_skbuild_project"'
        close (u)

        open (newunit=u, file=trim(generated_dir)//'/generated.f90', &
            status='replace')
        write (u, '(a)') 'module generated'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'end module generated'
        close (u)

        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)

        call assert(exitcode == 0, 'format check skips _skbuild trees')
        call assert(len_trim(output) == 0, &
            'format check ignores unformatted _skbuild sources')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_check_skips_skbuild_tree

    subroutine test_fmt_check_uses_fprettify_config()
        character(len=512) :: project_dir, src_dir, output
        integer :: u, exitcode

        call make_tmp_path('fo_fmt_config_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_config_project"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/.fprettify', status='replace')
        write (u, '(a)') 'indent = 2'
        write (u, '(a)') 'line-length = 88'
        write (u, '(a)') 'whitespace-concat = true'
        write (u, '(a)') 'comment-spacing = 2'
        write (u, '(a)') 'case = [1, 1, 1, 1]'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/lib.f90', status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  subroutine noop()'
        write (u, '(a)') '  end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)

        call assert(exitcode == 0, 'format check honors .fprettify')
        call assert(len_trim(output) == 0, &
            'format check accepts compatible fprettify options')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_check_uses_fprettify_config

    subroutine test_fmt_check_files_limits_scope()
        character(len=512) :: project_dir, src_dir, output
        character(len=512) :: files(1)
        integer :: u, exitcode

        call make_tmp_path('fo_fmt_files_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_files_project"'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/good.f90', status='replace')
        write (u, '(a)') 'module good'
        write (u, '(a)') '    implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine noop()'
        write (u, '(a)') '    end subroutine noop'
        write (u, '(a)') 'end module good'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/bad.f90', status='replace')
        write (u, '(a)') 'module bad'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module bad'
        close (u)

        files(1) = trim(src_dir)//'/good.f90'
        call fmt_sources(project_dir, FMT_SELECT_FILES, .true., .false., files, 1, &
            output, exitcode)
        call assert(exitcode == 0, 'format file list ignores unlisted files')
        call assert(len_trim(output) == 0, &
            'format file list keeps clean output for selected files')

        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)
        call assert(exitcode /= 0, 'full format check still scans project')
        call assert(index(output, 'bad.f90') > 0, &
            'full format check reports the unformatted file')

        files(1) = trim(src_dir)//'/bad.f90'
        call fmt_sources(project_dir, FMT_SELECT_FILES, .true., .false., files, 1, &
            output, exitcode)
        call assert(exitcode /= 0, 'format check of a listed unformatted file fails')
        call assert(index(output, 'bad.f90:2: needs formatting') > 0, &
            'format check names the file and first differing line')
        call assert(index(output, '  -implicit none') > 0 .and. &
            index(output, '  +    implicit none') > 0, &
            'format check shows the line before and after formatting')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_check_files_limits_scope

    subroutine test_fmt_files_limits_scope()
        character(len=512) :: project_dir, src_dir, output
        character(len=512) :: files(1)
        integer :: u, exitcode

        call make_tmp_path('fo_fmt_selected_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_selected_project"'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/selected.f90', status='replace')
        write (u, '(a)') 'module selected'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module selected'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/unlisted.f90', status='replace')
        write (u, '(a)') 'module unlisted'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module unlisted'
        close (u)

        files(1) = trim(src_dir)//'/selected.f90'
        call fmt_sources(project_dir, FMT_SELECT_FILES, .false., .false., files, 1, &
            output, exitcode)
        call assert(exitcode == 0, 'format file list formats selected file')

        call fmt_sources(project_dir, FMT_SELECT_FILES, .true., .false., files, 1, &
            output, exitcode)
        call assert(exitcode == 0, 'format file list leaves selected file clean')
        call assert(len_trim(output) == 0, &
            'format file list reports no selected file changes')

        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)
        call assert(exitcode /= 0, 'full format check still scans unlisted files')
        call assert(index(output, 'unlisted.f90') > 0, &
            'full format check reports unlisted unformatted file')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_files_limits_scope

    subroutine test_fmt_check_changed_uses_git_dirty_files()
        character(len=512) :: project_dir, src_dir, output
        character(len=512) :: fallback_files(1)
        integer :: u, exitcode

        call make_tmp_path('fo_fmt_git_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fmt_git_project"'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/good.f90', status='replace')
        write (u, '(a)') 'module good'
        write (u, '(a)') '    implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine noop()'
        write (u, '(a)') '    end subroutine noop'
        write (u, '(a)') 'end module good'
        close (u)

        open (newunit=u, file=trim(src_dir)//'/bad.f90', status='replace')
        write (u, '(a)') 'module bad'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module bad'
        close (u)

        call git_in(project_dir, [character(len=64) :: 'init', '-q'])
        call git_in(project_dir, [character(len=64) :: 'config', 'user.email', &
            'fo@example.invalid'])
        call git_in(project_dir, [character(len=64) :: 'config', 'user.name', 'fo-test'])
        call git_in(project_dir, [character(len=64) :: 'add', 'fpm.toml', &
            'src/good.f90', 'src/bad.f90'])
        call git_in(project_dir, [character(len=64) :: 'commit', '-q', '-m', 'init'])

        open (newunit=u, file=trim(src_dir)//'/good.f90', status='replace')
        write (u, '(a)') 'module good'
        write (u, '(a)') '    implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine noop()'
        write (u, '(a)') '    end subroutine noop'
        write (u, '(a)') '    subroutine noop2()'
        write (u, '(a)') '    end subroutine noop2'
        write (u, '(a)') 'end module good'
        close (u)

        fallback_files(1) = trim(src_dir)//'/bad.f90'
        call fmt_sources(project_dir, FMT_SELECT_CHANGED, .true., .false., &
            fallback_files, 1, output, exitcode)
        call assert(exitcode == 0, 'changed format check uses git dirty files')
        call assert(len_trim(output) == 0, &
            'changed format check ignores clean unformatted baseline files')

        call fmt_sources(project_dir, FMT_SELECT_ALL, .true., .false., no_files, 0, &
            output, exitcode)
        call assert(exitcode /= 0, 'full format check still sees baseline file')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_fmt_check_changed_uses_git_dirty_files

    subroutine test_full_json_includes_capabilities()
        use fo_capabilities, only: capabilities_t, capabilities_json
        type(check_result_t) :: res
        type(capabilities_t) :: cap
        character(len=2048) :: cap_json
        character(len=16384) :: line

        cap%compiler_id = 'gfortran'
        cap%compiler_version = '14.0'
        cap%has_openmp = .true.
        cap%has_module_output_dir = .true.
        cap%has_depfile = .true.
        call capabilities_json(cap, cap_json)

        res%build_ok = .true.
        res%tests_ok = .true.
        res%stage = 'done'
        res%elapsed = 0.1

        line = check_result_full_json(res, cap_json)
        call assert(index(line, '"diagnostics":[]') > 0, &
            'full json success includes empty diagnostics')
        call assert(index(line, '"stage":"done"') > 0, &
            'full json success includes stage')
        call assert(index(line, '"capabilities":{') > 0, &
            'full json includes capabilities object')
        call assert(index(line, '"fo_can_optimize":[') > 0, &
            'full json includes fo_can_optimize array')
        call assert(index(line, '"compiler_limited":[') > 0, &
            'full json includes compiler_limited array')

        line = check_result_full_json(res, '')
        call assert(index(line, '"capabilities"') == 0, &
            'full json without cap_json omits capabilities')
    end subroutine test_full_json_includes_capabilities

    subroutine make_bad_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call fs_remove_tree(trim(project_dir))
        call fs_make_dir(trim(project_dir)//'/src/nested')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_bad_project"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/broken.f90', status='replace')
        write (u, '(a)') 'module broken'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine fail()'
        write (u, '(a)') 'integer :: x'
        write (u, '(a)') 'x ='
        write (u, '(a)') 'end subroutine fail'
        write (u, '(a)') 'end module broken'
        close (u)
    end subroutine make_bad_project

    subroutine make_failing_test_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call fs_remove_tree(trim(project_dir))
        call fs_make_dir(trim(project_dir)//'/src')
        call fs_make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_failing_test_project"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/ok.f90', &
            status='replace')
        write (u, '(a)') 'module ok'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module ok'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_fail.f90', &
            status='replace')
        write (u, '(a)') 'program test_fail'
        write (u, '(a)') 'use ok, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'stop 1'
        write (u, '(a)') 'end program test_fail'
        close (u)
    end subroutine make_failing_test_project

    subroutine make_child_crash_test_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call fs_remove_tree(trim(project_dir))
        call fs_make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_child_crash_test_project"'
        close (u)

        open (newunit=u, file=trim(project_dir)// &
            '/test/test_child_crash.f90', status='replace')
        write (u, '(a)') 'program test_child_crash'
        write (u, '(a)') 'error stop 134'
        write (u, '(a)') 'end program test_child_crash'
        close (u)
    end subroutine make_child_crash_test_project

    subroutine make_tmp_path(prefix, path)
        character(len=*), intent(in) :: prefix
        character(len=*), intent(out) :: path

        call make_tmpfile(prefix, path)
    end subroutine make_tmp_path

    subroutine git_in(dir, arguments)
        character(len=*), intent(in) :: dir
        character(len=*), intent(in) :: arguments(:)
        integer :: status

        call run_git(dir, arguments, status)
        call assert(status == 0, 'git '//trim(arguments(1))//' in fixture')
    end subroutine git_in

    subroutine make_dir(path)
        character(len=*), intent(in) :: path

        call fs_make_dir(trim(path))
    end subroutine make_dir

    subroutine remove_dir(path)
        character(len=*), intent(in) :: path

        call fs_remove_tree(trim(path))
    end subroutine remove_dir

    subroutine test_compact_json_includes_test_results()
        type(check_result_t) :: res
        character(len=8192) :: json

        res%build_ok = .true.
        res%tests_ok = .true.
        res%stage = 'done'
        allocate (res%test_results(2))
        res%n_test_results = 2
        res%test_results(1)%name = 'test_cache'
        res%test_results(1)%n_pass = 8
        res%test_results(1)%n_fail = 0
        res%test_results(2)%name = 'test_dag'
        res%test_results(2)%n_pass = 15
        res%test_results(2)%n_fail = 0

        json = check_result_compact_json(res)
        call assert(index(json, '"tests"') > 0, 'compact json has tests key')
        call assert(index(json, '"test_cache"') > 0, 'compact json has test name')
        call assert(index(json, '"pass":8') > 0, 'compact json has pass count')
        call assert(index(json, '"fail":0') > 0, 'compact json has fail count')
        res%test_results(2)%name = 'test_'//repeat('n', 1200)
        json = check_result_compact_json(res)
        call assert(index(json, trim(res%test_results(2)%name)) > 0, &
            'compact json preserves a long public test result name')
    end subroutine test_compact_json_includes_test_results

    subroutine test_full_json_includes_test_results()
        type(check_result_t) :: res
        character(len=16384) :: json

        res%build_ok = .true.
        res%tests_ok = .true.
        res%stage = 'done'
        allocate (res%test_results(1))
        res%n_test_results = 1
        res%test_results(1)%name = 'test_scan'
        res%test_results(1)%n_pass = 30
        res%test_results(1)%n_fail = 0

        json = check_result_full_json(res, '')
        call assert(index(json, '"tests"') > 0, 'full json has tests key')
        call assert(index(json, '"test_scan"') > 0, 'full json has test name')
        call assert(index(json, '"pass":30') > 0, 'full json has pass count')
    end subroutine test_full_json_includes_test_results

    subroutine test_test_results_parse()
        type(check_result_t) :: res
        character(len=512) :: project_dir, src_dir, toml, src
        integer :: u

        call make_tmp_path('fo_test_results_project', project_dir)
        src_dir = trim(project_dir)//'/src'
        call fs_make_dir(trim(src_dir))

        toml = trim(project_dir)//'/fpm.toml'
        open (newunit=u, file=toml, status='replace')
        write (u, '(a)') 'name = "testpkg"'
        write (u, '(a)') 'version = "0.1.0"'
        close (u)

        src = trim(src_dir)//'/testmod.f90'
        open (newunit=u, file=src, status='replace')
        write (u, '(a)') 'module testmod'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine hello()'
        write (u, '(a)') 'end subroutine'
        write (u, '(a)') 'end module testmod'
        close (u)

        call fo_check_run(trim(project_dir), res)
        call assert(res%build_ok, 'parse test project builds')
        call fs_remove_tree(trim(project_dir))
    end subroutine test_test_results_parse

    subroutine test_padded_ctest_results_parse()
        type(test_result_entry_t), allocatable :: entries(:)
        character(len=512) :: log_file
        integer :: u, n, ierr

        call make_tmp_path('fo_padded_ctest_results', log_file)
        open (newunit=u, file=log_file, status='replace')
        write (u, '(a)') '  1/116 Test   #1: first ............   Passed  0.01 sec'
        write (u, '(a)') ' 99/116 Test  #99: ninety_nine ......   Passed  0.02 sec'
        write (u, '(a)') '100/116 Test #100: one_hundred ......   Passed  0.03 sec'
        write (u, '(a)') '116/116 Test #116: last ..............***Failed  0.04 sec'
        close (u)

        call parse_test_results(log_file, entries, n, ierr)
        call assert(ierr == 0 .and. n == 4, &
            'CTest parser retains every right-aligned test id')
        call assert(trim(entries(1)%name) == 'first' &
            .and. trim(entries(2)%name) == 'ninety_nine' &
            .and. trim(entries(3)%name) == 'one_hundred' &
            .and. trim(entries(4)%name) == 'last', &
            'CTest parser preserves names across id widths')
        call assert(trim(entries(1)%status) == 'PASS' &
            .and. trim(entries(3)%status) == 'PASS' &
            .and. trim(entries(4)%status) == 'FAIL', &
            'CTest parser preserves statuses across id widths')
        call fs_remove_file(trim(log_file))
    end subroutine test_padded_ctest_results_parse

    subroutine test_results_beyond_initial_capacity()
        !! A failure past the initial buffer size must still be reported. The
        !! parser used to stop at 256 entries, so a large suite printed a
        !! passing-looking count while the actual failures were dropped.
        integer, parameter :: n_pass = 400
        type(test_result_entry_t), allocatable :: entries(:)
        character(len=512) :: log_file
        character(len=64) :: name
        integer :: u, n, ierr, i, n_fail

        call make_tmp_path('fo_many_results', log_file)
        open (newunit=u, file=log_file, status='replace')
        do i = 1, n_pass
            write (name, '(a,i0)') 'test_pass_', i
            write (u, '(a)') 'TEST_RESULT '//trim(name)//' PASS -     0.00'
        end do
        write (u, '(a)') 'TEST_RESULT test_late_boom FAIL 1     0.01'
        close (u)

        call parse_test_results(log_file, entries, n, ierr)
        call assert(ierr == 0 .and. n == n_pass + 1, &
            'parser keeps every result past the initial capacity')
        n_fail = 0
        do i = 1, n
            if (trim(entries(i)%status) == 'FAIL') n_fail = n_fail + 1
        end do
        call assert(n_fail == 1, 'a failure past the initial capacity survives')
        call assert(trim(entries(n)%name) == 'test_late_boom', &
            'the late failing test keeps its name')
        call fs_remove_file(trim(log_file))
    end subroutine test_results_beyond_initial_capacity

    subroutine test_failed_names_beyond_initial_capacity()
        character(len=512) :: log_file
        character(len=:), allocatable :: names(:), long_name
        integer :: unit, i, count

        long_name = 'failure_'//repeat('l', 5000)
        call make_tmp_path('fo_many_failures', log_file)
        open (newunit=unit, file=log_file, status='replace')
        do i = 1, 299
            write (unit, '(a,i0,a)') 'fo: test target failure_', i, &
                ' returned exit code 1'
        end do
        write (unit, '(a)') 'fo: test target '//long_name//' returned exit code 1'
        write (unit, '(a)') 'fo: test target '//long_name//' returned exit code 1'
        close (unit)
        call collect_failed_test_names(log_file, names, count)
        call assert(count == 300, &
            'failed target collector preserves exact count beyond 64')
        call assert(trim(names(300)) == long_name, &
            'full failure identity beyond4096 is retained once')
        open (newunit=unit, file=log_file, status='old')
        close (unit, status='delete')
    end subroutine test_failed_names_beyond_initial_capacity

    subroutine test_failure_stdout_shown()
        type(test_result_entry_t), allocatable :: entries(:)
        character(len=512) :: log_file
        character(len=:), allocatable :: output
        integer :: u, n, ierr

        call make_tmp_path('fo_failure_stdout', log_file)
        open (newunit=u, file=log_file, status='replace')
        write (u, '(a)') '--- stdout test_boom ---'
        write (u, '(a)') ''
        write (u, '(a)') 'FAIL: boom happened  '
        write (u, '(a)') '--- end stdout test_boom ---'
        write (u, '(a)') 'fo: test target test_boom returned exit code 1'
        write (u, '(a)') 'TEST_RESULT test_ok PASS -     0.00'
        write (u, '(a)') 'TEST_RESULT test_boom FAIL 1     0.01'
        close (u)

        call parse_test_results(log_file, entries, n, ierr)
        call assert(ierr == 0 .and. n == 2, 'failure log parses two results')
        call format_test_results_text(entries, n, log_file, .true., output)
        call assert(index(output, '--- captured stdout ---') > 0, &
            'failure output includes captured-stdout markers')
        call assert(index(output, 'FAIL: boom happened') > 0, &
            'failure output includes the test stdout')
        call assert(index(output, '  '//achar(10)// &
            '  FAIL: boom happened  '//achar(10)) > 0, &
            'native stdout preserves initial blank line and trailing spaces')
        call assert(index(output, 'test_ok') == 0, &
            'summary mode hides passing tests')
        call fs_remove_file(trim(log_file))
    end subroutine test_failure_stdout_shown

    integer function count_fmt_markers() result(n)
        character(len=512) :: root
        character(len=512), allocatable :: markers(:)

        allocate (markers(4096))
        call cache_store_root(root)
        call fs_collect_files(trim(root), '', '-fmt', '', markers, n)
    end function count_fmt_markers

end program test_check
