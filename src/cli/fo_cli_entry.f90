module fo_cli_entry
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit, real64, int64
    use, intrinsic :: iso_c_binding, only: c_long_long
    use fo_scan, only: scan_unit_t, scan_dir, MAX_PATH
    use fx_dag, only: dag_t, dag_topo_sort
    use fo_dag_bridge, only: build_dag_from_units
    use fo_build_backend, only: backend_t, detect_backend, backend_build, &
        backend_test, backend_test_names, BACKEND_NONE, &
        BACKEND_NATIVE, BACKEND_CMAKE, profile_flags, backend_profile
    use fo_check, only: fo_changed_modules, &
        collect_failed_test_names, should_report_frontend_diagnostics
    use fo_diagnostics, only: diagnostic_t, diagnostic_from_log, &
        array_temporary_warnings_from_log, frontend_diagnostics_from_file, &
        FO_DIAG_SEVERITY_ERROR
    use fo_reserve, only: reserve
    use fo_util, only: make_tmpfile, delete_tmpfile, wall_time_seconds
    use fo_fs, only: fs_stat, fs_canonical_path
    use fo_build_tree, only: native_output_dir
    use fo_test_results, only: test_result_entry_t, &
        parse_test_results, format_test_results_text, format_test_results_json, &
        test_results_set_durations
    use fo_test_random, only: select_random_tests
    use fortstd_string, only: string_t
    use fo_project_model, only: model_request_t, model_selection_t, &
        project_model_t, model_find_case, model_select, SELECT_EMPTY, SELECT_OK, &
        CASE_SELECTED, model_case_t
    use fo_project_load, only: project_set_changed_base
    use fo_project_load, only: project_has_model, &
        project_run_cases, project_list_text, project_list_json, &
        project_select, project_run_affected, &
        project_load, project_inventory_cases, project_build_cases, &
        project_list_expand
    use fo_test_budget, only: test_set_retry_options, test_strict_flaky
    use fo_fmt, only: fmt_sources, FMT_SELECT_ALL, FMT_SELECT_FILES, FMT_SELECT_CHANGED, &
        write_git_changed_source_list
    use fo_process, only: process_exit, process_run_argv_logged, argv_push, &
        process_configure_openmp, process_enter_toolchain, &
        process_restore_toolchain, process_export_self_driver, &
        process_configure_pkg_config
    use fo_source_files, only: is_fortran_source
    use fo_ffc_cli, only: ffc_cmd_build, ffc_cmd_run, ffc_native_requested
    use fo_hook, only: hook_cli
    use fo_driver, only: driver_remember_image
    use fo_gremlin_cli, only: gremlin_cli_run, print_gremlin_usage
    use fo_commands, only: command_graph, command_info, command_changed, &
        command_clean, command_install, command_check, command_lint, &
        failed_tests_text
    use fo_scratch_run, only: scratch_run
    use fo_exec_target, only: resolve_exec_target, exec_target_is_app, &
        exec_target_is_test, exec_args_t, parse_exec_args, exec_uses_cmake_model, &
        resolve_cmake_exec
    use fo_build_tree, only: native_other_builds
    use fo_cover, only: fo_cover_run
    use fo_lock, only: lock_write
    use fo_scaffold, only: scaffold_project
    use fo_version_info, only: FO_VERSION
    use fo_progress, only: progress_suppress
    use fo_test_cache, only: test_cache_run, test_case_digests
    use fo_case_list, only: case_list_read, case_list_parse
    use fo_json_object, only: json_object_member
    use fortstd_json_build, only: json_escape_string
    use fo_junit, only: junit_write
    use fo_case_filter, only: partition_parse, partition_keep
    use fo_doc, only: doc_cli, doc_print_usage
    implicit none

    private
    public :: cli_entry

contains

    subroutine scan_shard_cli(nargs)
        !! Internal worker of the parallel cold scan (fo_scan).
        use fo_scan, only: scan_shard_main
        integer, intent(in) :: nargs
        character(len=4096) :: list, mode

        list = ''
        mode = ''
        if (nargs >= 2) call get_command_argument(2, list)
        if (nargs >= 3) call get_command_argument(3, mode)
        if (len_trim(list) > 0) call scan_shard_main(trim(list), trim(mode) == 'fallback')
        ! A worker's results are the scan cache entries it wrote; leave the
        ! shared hash memo to the parent instead of rewriting it per worker.
        call exit(0)
    end subroutine scan_shard_cli

    subroutine cli_entry()
        character(len=256) :: action
        integer :: nargs

        call driver_remember_image()
        nargs = command_argument_count()
        action = ''
        if (nargs > 0) call get_command_argument(1, action)
        if (trim(action) == '__scan-shard') then
            call scan_shard_cli(nargs)
            return
        end if
        ! Help is a parser result, not a command execution. Resolve it before the
        ! command dispatcher configures the process environment or any handler can
        ! acquire a project lock, build, refresh, or install.
        if (dispatch_help(nargs, trim(action))) stop
        ! Build/test pipelines benefit from sleeping compiler workers, but an
        ! executable launched by `fo exec` (or its `fo run` alias) must inherit
        ! the caller's OpenMP policy.  Injecting OMP_WAIT_POLICY=PASSIVE here
        ! otherwise changes the benchmark/runtime behavior of the target.
        if (nargs == 0 .or. (trim(action) /= 'exec' .and. trim(action) /= 'run')) then
            call process_configure_openmp()
            ! Every way to run a test names the same driver, so each reuses the
            ! results of the others.
            call process_export_self_driver()
        end if
        call process_configure_pkg_config()
        if (nargs == 0) then
            call gremlin_cli_run()
            stop
        end if

        select case (trim(action))
        case ('hook')
            call hook_cli()
        case ('check')
            call cmd_check()
        case ('changed')
            call cmd_changed()
        case ('graph')
            call cmd_graph()
        case ('build')
            if (ffc_native_requested()) then
                call ffc_cmd_build()
            else
                call cmd_build()
            end if
        case ('test')
            if (first_option() == '--users') then
                call cmd_pins(users=.true.)
            else
                call cmd_test()
            end if
        case ('verify')
            call cmd_verify()
        case ('gremlin')
            call gremlin_cli_run()
        case ('cover')
            call fo_cover_run()
        case ('exec')
            call cmd_exec()
        case ('run')
            if (ffc_native_requested()) then
                call ffc_cmd_run()
            else
                call cmd_exec()
            end if
        case ('info')
            call cmd_info()
        case ('lint')
            call cmd_lint()
        case ('fmt')
            call cmd_fmt()
        case ('clean')
            call cmd_clean()
        case ('update')
            if (first_option() == '--pins') then
                call cmd_pins(users=.false.)
            else
                call cmd_update()
            end if
        case ('install')
            call cmd_install()
        case ('lock')
            call cmd_lock()
        case ('watch')
            call cmd_watch()
        case ('mcp-server')
            call cmd_mcp_server()
        case ('lsp')
            call cmd_lsp()
        case ('new')
            call cmd_new()
        case ('init')
            call cmd_init()
        case ('doc')
            call doc_cli()
        case ('version', '--version')
            write (output_unit, '(a)') 'fo '//FO_VERSION
        case ('help', '--help', '-h')
            call print_usage()
        case default
            write (error_unit, '(a)') 'fo: unknown command: '//trim(action)
            call print_usage()
            stop 1
        end select

    contains

        subroutine cmd_verify()
            ! staged pipeline: static -> build -> test -> lint
            type(backend_t) :: b
            type(dag_t) :: dag
            type(scan_unit_t), allocatable :: units(:)
            integer :: n_units, ierr, exitcode
            integer, allocatable :: order(:), changed_ids(:), affected_ids(:)
            integer :: n_order, n_changed, n_affected
            integer :: n_cached, i, n_test_names
            real(real64) :: t0, t1
            character(len=MAX_PATH), allocatable :: filenames(:), changed_files(:)
            character(len=512) :: build_log, test_log
            character(len=:), allocatable :: failed_tests(:)
            integer :: n_failed_tests
            logical :: has_cycle

            t0 = wall_time_seconds()

            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (output_unit, '(a)') 'fo: no Fortran project detected'
                return
            end if

            ! 1. static: scan + DAG cycle check
            call scan_dir(trim(b%project_dir), units, n_units, ierr)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'Static: FAIL scan error'
                stop 1
            end if

            ! graceful skip for non-Fortran directories
            if (n_units == 0) return

            call build_dag_from_units(units, n_units, dag)
            allocate (order(dag%n_nodes))
            call dag_topo_sort(dag, order, n_order, has_cycle)
            if (has_cycle) then
                write (error_unit, '(a,i0,a,i0,a)') &
                    'Static: warning: ', dag%n_nodes - n_order, ' of ', dag%n_nodes, &
                    ' modules in possible cycle (continuing with build)'
            end if

            ! compute changed modules (rebuilds dag internally)
            call fo_changed_modules(trim(b%project_dir), dag, changed_ids, n_changed, &
                affected_ids, n_affected, n_cached, ierr, &
                filenames=filenames)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'Static: FAIL scan or dag error'
                stop 1
            end if

            write (output_unit, '(a,i0,a,i0,a,i0,a)') &
                'Static: OK (', dag%n_nodes, ' modules, ', n_changed, &
                ' changed, ', n_affected, ' affected)'

            ! 2. build through the action/output store
            call make_tmpfile('fo-build', build_log)
            call backend_build(b, exitcode, log_file=build_log)
            if (exitcode /= 0) then
                write (error_unit, '(a)') 'Build: FAIL'
                call report_build_result(build_log)
                call process_exit(1)
            end if
            call report_array_temporary_warnings(build_log)
            call delete_tmpfile(build_log)
            write (output_unit, '(a)') 'Build: OK'

            ! 3. test: the cases the Git delta affects (the selection of
            ! `fo test --only-changed`; the default selection, slow excluded)
            call make_tmpfile('fo-test', test_log)
            call project_run_affected(b, '', .false., test_log, exitcode, &
                n_test_names)
            if (n_test_names == 0 .and. exitcode == 0) then
                call delete_tmpfile(test_log)
                t1 = wall_time_seconds()
                write (output_unit, '(a,f0.1,a)') &
                    'Tests: skipped, no affected tests (', t1 - t0, 's)'
            else
                if (exitcode /= 0) then
                    call collect_failed_test_names(test_log, failed_tests, &
                        n_failed_tests)
                    write (error_unit, '(a)') 'Tests: FAIL'
                    call report_failed_tests(failed_tests, n_failed_tests)
                    call process_exit(1)
                end if
                call delete_tmpfile(test_log)
                write (output_unit, '(a)') 'Tests: OK'
            end if

            ! 4. lint: unused imports (skip compiler warnings in pipeline)
            block
                use fo_lint, only: lint_finding_t, lint_files
                type(lint_finding_t), allocatable :: findings(:)
                character(len=MAX_PATH), allocatable :: lint_files_list(:)
                character(len=MAX_PATH) :: lint_line
                character(len=512) :: lint_list_file
                integer :: n_findings, li, lint_unit, lint_ios, n_lint_files
                logical :: git_ok

                call reserve(lint_files_list, n_changed)
                call make_tmpfile('fo-lint-files', lint_list_file)
                call write_git_changed_source_list(trim(b%project_dir), &
                    lint_list_file, git_ok, &
                    n_lint_files)
                if (git_ok) then
                    n_lint_files = 0
                    open (newunit=lint_unit, file=trim(lint_list_file), &
                        status='old', iostat=lint_ios)
                    if (lint_ios == 0) then
                        do
                            read (lint_unit, '(a)', iostat=lint_ios) lint_line
                            if (lint_ios /= 0) exit
                            n_lint_files = n_lint_files + 1
                            call reserve(lint_files_list, n_lint_files)
                            lint_files_list(n_lint_files) = trim(lint_line)
                        end do
                        close (lint_unit)
                    end if
                else
                    n_lint_files = n_changed
                    do i = 1, n_changed
                        lint_files_list(i) = filenames(changed_ids(i))
                    end do
                end if
                call delete_tmpfile(lint_list_file)

                call lint_files(trim(b%project_dir), lint_files_list, &
                    n_lint_files, findings, n_findings)
                if (n_findings > 0) then
                    do li = 1, n_findings
                        write (error_unit, '(a,a,i0,a,a,a,a)') &
                            trim(findings(li)%file), ':', findings(li)%line, &
                            ': unused import ', trim(findings(li)%symbol), &
                            ' from ', trim(findings(li)%module_name)
                    end do
                    write (error_unit, '(a,i0,a)') &
                        'Lint: FAIL (', n_findings, ' unused imports)'
                    stop 1
                end if

                ! Test programs that cannot fail the build. Text-only, so it runs
                ! here rather than in lint_compiler: a rule reachable only through
                ! the compile-based deep lint would never run in this pipeline,
                ! which is the path the project mandates before every commit.
                block
                    use fo_lint, only: lint_warning_t, lint_testfail_files
                    type(lint_warning_t), allocatable :: tf(:)
                    integer :: n_tf, ti

                    call lint_testfail_files(trim(b%project_dir), lint_files_list, &
                        n_lint_files, tf, n_tf)
                    if (n_tf > 0) then
                        do ti = 1, n_tf
                            write (error_unit, '(a,a,i0,a,a)') &
                                trim(tf(ti)%file), ':', tf(ti)%line, ': ', &
                                trim(tf(ti)%message)
                        end do
                        write (error_unit, '(a,i0,a)') &
                            'Lint: FAIL (', n_tf, ' test programs cannot fail)'
                        stop 1
                    end if
                    deallocate (tf)
                end block
            end block
            write (output_unit, '(a)') 'Lint: OK'

            ! 5. fmt --check
            block
                integer :: fmt_exit
                character(len=8192) :: fmt_out
                call reserve(changed_files, n_changed)
                do i = 1, n_changed
                    changed_files(i) = filenames(changed_ids(i))
                end do
                call fmt_sources(trim(b%project_dir), FMT_SELECT_CHANGED, .true., .false., &
                    changed_files, n_changed, fmt_out, fmt_exit)
                if (len_trim(fmt_out) > 0) write (error_unit, '(a)') trim(fmt_out)
                if (fmt_exit /= 0) write (error_unit, '(a)') 'Fmt: WARN'
            end block

            t1 = wall_time_seconds()
            write (output_unit, '(a,f0.1,a)') 'All stages passed (', t1 - t0, 's)'
        end subroutine cmd_verify

        subroutine print_usage()
            write (output_unit, '(a)') 'fo - Fortran build driver'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'Run in or below fpm.toml or CMakeLists.txt.'
            write (output_unit, '(a)') 'Scans modules, builds the DAG, caches by hash.'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'usage: fo [command]'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') '  (none)     start or attach Gremlin for this project'
            write (output_unit, '(a)') '  verify     static -> build -> test -> lint -> fmt hint'
            write (output_unit, '(a)') '  build      build only (--flag "-O0")'
            write (output_unit, '(a)') &
                '  build --tests   also build test programs (--case NAME: what NAME needs)'
            write (output_unit, '(a)') &
                '  build --debug   add -g -O0 -fcheck=all,no-recursion -fbacktrace'
            write (output_unit, '(a)') &
                '  build --asan    debug flags plus -fsanitize=address,undefined'
            write (output_unit, '(a)') '  test       run tests (--only-changed, --all)'
            write (output_unit, '(a)') '  gremlin    continuous generation testing'
            write (output_unit, '(a)') '  cover      run tests with coverage, then fortcov'
            write (output_unit, '(a)') &
                '  exec [--cwd <dir>] [--no-build] <t> [args]  build then run target'
            write (output_unit, '(a)') &
                '  run --native <source> [args]  compile with ffc, then run'
            write (output_unit, '(a)') &
                '  build --native [-o <exe>] <source>...  compile and link with ffc'
            write (output_unit, '(a)') '  check      build + test, one-line status'
            write (output_unit, '(a)') '  check --json=compact  bounded agent JSON'
            write (output_unit, '(a)') '  check --json=full  JSON status with diagnostics'
            write (output_unit, '(a)') '  changed    list changed and affected modules'
            write (output_unit, '(a)') '  graph      module dependency graph'
            write (output_unit, '(a)') '  graph --dot  graph in Graphviz DOT format'
            write (output_unit, '(a)') '  graph --layers [--json]  layering check (exit 1 on violation)'
            write (output_unit, '(a)') '  fmt [paths...]  format sources (project fprettify config if present)'
            write (output_unit, '(a)') '  fmt --changed  format Git-dirty Fortran sources'
            write (output_unit, '(a)') '  fmt --check  check formatting without modifying files'
            write (output_unit, '(a)') '  watch      rebuild on file changes (shared provider)'
            write (output_unit, '(a)') '  watch --fmt  auto-format changed files before rebuild'
            write (output_unit, '(a)') '  lint       unused imports, gfortran warnings, safety checks'
            write (output_unit, '(a)') '  lint --json  lint results as JSON'
            write (output_unit, '(a)') '  lint --fix   remove unused imports in place'
            write (output_unit, '(a)') '  lint --no-safety         skip the safe-profile checks'
            write (output_unit, '(a)') '  lint --library-roots     public module procedures as entry points'
            write (output_unit, '(a)') '  lint --unsafe-inventory  marked and unmarked unsafe sites per kind'
            write (output_unit, '(a)') '  lint --possible=CODES    also report possible findings 802,804,...'
            write (output_unit, '(a)') '  lint --all               report every possible finding'
            write (output_unit, '(a)') '  lint --strict            fail on everything neither proven nor marked unsafe'
            write (output_unit, '(a)') '  lint --guard [BASE]      weakened contracts, new unsafe markers since BASE'
            write (output_unit, '(a)') '  clean      drop project build tree (--cache also purges shared store)'
            write (output_unit, '(a)') '  clean --stale  drop unreferenced artifacts (--keep N rescues newest N)'
            write (output_unit, '(a)') '  update     re-fetch git/registry dependencies on the next build (--pins: raise pins)'
            write (output_unit, '(a)') &
                '  install    install release app executables into prefix/bin'
            write (output_unit, '(a)') '  lock       write fo.lock for current compiler, flags, and deps'
            write (output_unit, '(a)') '  doc        run doc examples, then fdoc into build/doc'
            write (output_unit, '(a)') '  info       backend, file count, module count'
            write (output_unit, '(a)') '  info --capabilities  compiler and tooling limits'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'integration:'
            write (output_unit, '(a)') '  mcp-server  MCP JSON-RPC on stdin/stdout'
            write (output_unit, '(a)') '  lsp         LSP server (debounced unsaved diagnostics)'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'fo version    print version'
        end subroutine print_usage

        logical function dispatch_help(argument_count, command) result(handled)
            integer, intent(in) :: argument_count
            character(len=*), intent(in) :: command
            character(len=256) :: arg
            integer :: i
            logical :: end_options

            handled = .false.
            if (command == 'help') then
                handled = .true.
                if (argument_count >= 2) then
                    call get_command_argument(2, arg)
                    if (trim(arg) == 'format') then
                        write (error_unit, '(a)') 'fo: unknown command: format'
                        call process_exit(1)
                    end if
                    call print_command_help(trim(arg))
                else
                    call print_usage()
                end if
                return
            end if
            if (command == '--help' .or. command == '-h') then
                call print_usage()
                handled = .true.
                return
            end if
            if (command == 'format') return
            ! fo gremlin renders per-action help from its option table.
            if (command == 'gremlin') return
            if (command == 'exec' .or. command == 'run') then
                i = 2
                do while (i <= argument_count)
                    call get_command_argument(i, arg)
                    if (trim(arg) == '--help' .or. trim(arg) == '-h') then
                        call print_command_help(command)
                        handled = .true.
                        return
                    end if
                    if (trim(arg) == '--') exit
                    if (arg(1:1) /= '-') exit
                    if (trim(arg) == '--cwd' .or. trim(arg) == '--flag' .or. &
                        trim(arg) == '--profile' .or. trim(arg) == '--features') i = i + 1
                    i = i + 1
                end do
                return
            end if
            if (command == 'test') then
                end_options = .false.
                do i = 2, argument_count
                    call get_command_argument(i, arg)
                    if (.not. end_options .and. trim(arg) == '--') then
                        end_options = .true.
                        cycle
                    end if
                    if (end_options) cycle
                    if (trim(arg) == '--help' .or. trim(arg) == '-h') then
                        call print_command_help(command)
                        handled = .true.
                        return
                    end if
                end do
                return
            end if
            do i = 2, argument_count
                call get_command_argument(i, arg)
                if (trim(arg) == '--help' .or. trim(arg) == '-h') then
                    call print_command_help(command)
                    handled = .true.
                    return
                end if
            end do
        end function dispatch_help

        subroutine print_command_help(command)
            character(len=*), intent(in) :: command

            select case (command)
            case ('hook')
                write(output_unit, '(a)') 'usage: fo hook pre-commit [--json] [--bounded | --prepare]'
            case ('install')
                call print_install_usage()
            case ('test')
                call print_test_usage()
            case ('verify')
                write (output_unit, '(a)') &
                    'usage: fo verify  static checks, build, tests, lint and format hint'
            case ('exec')
                call print_exec_usage()
            case ('run')
                call print_run_usage()
            case ('clean')
                write (output_unit, '(a)') 'usage: fo clean [--cache|--all|--stale|--gremlin] [--keep N]'
                write (output_unit, '(a)') '  --help, -h  show this help without deleting files'
            case ('check')
                write (output_unit, '(a)') &
                    'usage: fo check [--json=compact|--json=full]'
            case ('gremlin')
                call print_gremlin_usage(output_unit, 'help')
            case ('doc')
                call doc_print_usage(output_unit)
            case ('update')
                write (output_unit, '(a)') 'usage: fo update'
                write (output_unit, '(a)') '  re-fetch git and registry dependencies on the next build'
                write (output_unit, '(a)') 'usage: fo update --pins [--only NAME,...] [--then COMMAND] [DIR ...]'
                write (output_unit, '(a)') '  raise pinned commits to the head of their repositories, then run fo test'
                write (output_unit, '(a)') '  DIR             projects, done in the order of their dependencies'
                write (output_unit, '(a)') '  --only NAME,... these repositories; default: those of the same owner'
                write (output_unit, '(a)') '  --then COMMAND  run in each project that passed, such as a commit'
                write (output_unit, '(a)') '  The first failure stops. The next run continues there.'
            case ('fmt')
                write (output_unit, '(a)') 'usage: fo fmt [--changed] [--check] [paths...]'
                write (output_unit, '(a)') '  -h, --help  show this help without formatting files'
            case default
                write (output_unit, '(a)') 'usage: fo '//trim(command)//' [options]'
                write (output_unit, '(a)') &
                    '  -h, --help  show this help without running the command'
            end select
        end subroutine print_command_help

        subroutine print_install_usage()
            write (output_unit, '(a)') 'usage: fo install [--prefix PATH]'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') &
                'Install the release binary into PREFIX/bin (default: $HOME/.local/bin).'
            write (output_unit, '(a)') 'options:'
            write (output_unit, '(a)') '  --prefix PATH  installation prefix'
            write (output_unit, '(a)') '  -h, --help     show this help without installing'
        end subroutine print_install_usage

        subroutine print_test_usage(unit)
            integer, optional, intent(in) :: unit
            integer :: out

            out = output_unit
            if (present(unit)) out = unit
            write (out, '(a)') &
                'usage: fo test [--profile NAME] [--flag FLAGS] [options] [name|glob ...]'
            write (out, '(a)') ''
            write (out, '(a)') 'Run project tests from fpm.toml or CTest.'
            write (out, '(a)') ''
            write (out, '(a)') 'options:'
            write (out, '(a)') '  --users DIR ... run the tests of these projects with this one in'
            write (out, '(a)') '                  place of the commit they pin; has to come first'
            write (out, '(a)') '  --only-changed  cases affected by changes since Git HEAD'
            write (out, '(a)') '  --since REF     cases affected by changes since Git revision REF'
            write (out, '(a)') '  --all           include slow tests'
            write (out, '(a)') '  --registered-only'
            write (out, '(a)') '                  skip named tests this build does not register'
            write (out, '(a)') '                  (with a note); an empty selection is not an error'
            write (out, '(a)') '  --no-build      run the selected tests without building'
            write (out, '(a)') '  -L, --label RE  select cases with a label matching RE (repeat: AND)'
            write (out, '(a)') '  -LE, --exclude-label RE'
            write (out, '(a)') '                  drop cases whose labels match RE (repeat: AND)'
            write (out, '(a)') '  --layer NAME    select cases of layer NAME (repeat: union)'
            write (out, '(a)') '  -E, --filter EXPR'
            write (out, '(a)') '                  case filter, e.g. ''name(core_*) & !slow & affected()'''
            write (out, '(a)') '                  (name(GLOB) label(RE) layer(NAME) WORD affected() failed()'
            write (out, '(a)') '                  with & | ! and parentheses; ANDed with the other flags)'
            write (out, '(a)') '  --rerun         run every selected case, reuse no recorded PASS'
            write (out, '(a)') '  --no-cache      neither reuse nor record PASS results (Gremlin cases)'
            write (out, '(a)') '  --junit PATH    also write JUnit XML of the results to PATH'
            write (out, '(a)') '  --partition hash:K/N | count:K/N | cost:K/N'
            write (out, '(a)') '                  run only part K of N of the selected cases; cost'
            write (out, '(a)') '                  balances declared time limits times processors'
            write (out, '(a)') '  --cases FILE    run exactly the cases of a --list --json object'
            write (out, '(a)') '                  (- reads standard input); with --json=full every'
            write (out, '(a)') '                  result carries its closure_digest'
            write (out, '(a)') '  --list          print the selection and build plan; no build'
            write (out, '(a)') '                  (cases of built executables are listed)'
            write (out, '(a)') '  --retries N     retry a failed test N times; pass after fail is FLAKY'
            write (out, '(a)') '  --durations N   end the report with the N slowest cases that ran'
            write (out, '(a)') '  --strict-flaky  a FLAKY test fails the run'
            write (out, '(a)') '  --random N      sample N tests without replacement'
            write (out, '(a)') '  --seed S        replay a random sample with seed S'
            write (out, '(a)') '  --verbose       show all tests (default for named runs)'
            write (out, '(a)') '  --json          compact JSON: verdict, failures with excerpts'
            write (out, '(a)') '  --json=full     JSON with every case and its complete output'
            write (out, '(a)') '  --quiet         summary only: no per-case lines while running'
            write (out, '(a)') '  --summary       same as --quiet'
            write (out, '(a)') '  --profile NAME  use release, debug, or asan flags'
            write (out, '(a)') '  --flag FLAGS    append compiler flags'
            write (out, '(a)') '  -h, --help      show this help'
            write (out, '(a)') ''
            write (out, '(a)') 'examples:'
            write (out, '(a)') '  fo test'
            write (out, '(a)') '  fo test test_cpp6d_vs_gc'
            write (out, '(a)') '  fo test ''test_core_*'' -LE slow'
            write (out, '(a)') '  fo test --list --json -L unit'
            write (out, '(a)') '  fo test --only-changed'
            write (out, '(a)') '  fo test --random 12 --seed 1729'
        end subroutine print_test_usage

        subroutine print_exec_usage(unit)
            integer, optional, intent(in) :: unit
            integer :: out

            out = output_unit
            if (present(unit)) out = unit
            write (out, '(a)') &
                'usage: fo exec [options] <target> [args...]'
            write (out, '(a)') ''
            write (out, '(a)') 'Build incrementally, resolve a target, then run it.'
            write (out, '(a)') 'Options go before the target; later words go to the program.'
            write (out, '(a)') ''
            write (out, '(a)') 'options:'
            write (out, '(a)') '  --cwd <dir>       run the target in this directory'
            write (out, '(a)') '  --no-build        resolve and run without rebuilding'
            write (out, '(a)') '  --flag <flags>    build with extra compiler flags'
            write (out, '(a)') '  --profile <name>  build profile: debug, release, asan'
            write (out, '(a)') '  --release         same as --profile release'
            write (out, '(a)') '  -h, --help        show this help'
            write (out, '(a)') ''
            write (out, '(a)') 'Each flag set has its own build tree. --flag/--profile also'
            write (out, '(a)') 'select the tree under --no-build; a binary built with other'
            write (out, '(a)') 'flags is never run in its place.'
            write (out, '(a)') ''
            write (out, '(a)') 'examples:'
            write (out, '(a)') '  fo exec simple simple.in'
            write (out, '(a)') '  fo exec --cwd /tmp/run simple simple.in'
            write (out, '(a)') '  fo build --release && fo exec --release --no-build simple in'
        end subroutine print_exec_usage

        subroutine print_run_usage()
            write (output_unit, '(a)') 'usage: fo run [options] <target|FILE.f90> [args...]'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'Build an application or example incrementally and run it.'
            write (output_unit, '(a)') 'Options go before the target; later words go to the program.'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'options:'
            write (output_unit, '(a)') '  --cwd <dir>       run the program in this directory'
            write (output_unit, '(a)') '  --no-build        run without rebuilding the project'
            write (output_unit, '(a)') '  --flag <flags>    build with extra compiler flags'
            write (output_unit, '(a)') '  --profile <name>  build profile: debug, release, asan'
            write (output_unit, '(a)') '  --release         same as --profile release'
            write (output_unit, '(a)') '  -h, --help        show this help'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'Scratch programs (CMake projects): an existing FILE.f90 that'
            write (output_unit, '(a)') 'uses project modules runs against the configured build tree.'
            write (output_unit, '(a)') 'fo picks the smallest executable target that links every'
            write (output_unit, '(a)') 'library providing those modules, builds that target, then'
            write (output_unit, '(a)') 'compiles FILE with its Fortran flags and module paths and'
            write (output_unit, '(a)') 'links it with its link line in a private temporary'
            write (output_unit, '(a)') 'directory. The build tree changes only by building that'
            write (output_unit, '(a)') 'target; objects and modules of FILE stay private.'
            write (output_unit, '(a)') ''
            write (output_unit, '(a)') 'examples:'
            write (output_unit, '(a)') '  fo run simple simple.in'
            write (output_unit, '(a)') '  fo run /tmp/probe.f90 0.5'
        end subroutine print_run_usage

        subroutine cmd_check()
            character(len=:), allocatable :: text, err_text
            integer :: output_mode, mode_ierr, exitcode

            if (has_arg('--help') .or. has_arg('-h')) then
                write (output_unit, '(a)') &
                    'usage: fo check [--json=compact|--json=full]'
                return
            end if
            call check_output_mode(output_mode, mode_ierr)
            if (mode_ierr /= 0) then
                write (error_unit, '(a)') &
                    'fo check: unknown option (use --help for supported options)'
                call process_exit(1)
            end if
            ! The configured compiler is authoritative. FortFront only enriches a
            ! compiler build failure; it never overrides a successful build.
            call command_check('.', output_mode, .false., text, err_text, exitcode)
            call emit_command(text, err_text, exitcode)
        end subroutine cmd_check

        subroutine report_failed_tests(failed, n_failed)
            character(len=*), intent(in) :: failed(:)
            integer, intent(in) :: n_failed

            write (error_unit, '(a)', advance='no') failed_tests_text(failed, n_failed)
        end subroutine report_failed_tests

        subroutine cmd_exec()
            !! Build incrementally, then exec the built <target> with the remaining
            !! args, inheriting the terminal. The sanctioned way to run a built
            !! binary (app or test): it can never be stale, because the build runs
            !! first and fo's cache is content-addressed. Running build/fo/bin
            !! executables by hand skips that and may execute an artifact older
            !! than the current sources. The requested flags (--flag, --profile,
            !! --release) select the build tree, also with --no-build, so a binary
            !! built with other flags is never run in its place.
            type(backend_t) :: b
            type(exec_args_t) :: parsed
            integer :: exitcode, i, n_words
            character(len=4096), allocatable :: words(:)
            character(len=512) :: build_log, configure_log, bin_path
            character(len=1024) :: all_flags
            character(len=len(parsed%target)) :: selected_tests(1)
            character(len=:), allocatable :: packed, message
            integer :: n_args
            logical :: exists, configured, uses_model, scratch

            n_words = max(0, command_argument_count() - 1)
            allocate (words(n_words))
            do i = 1, n_words
                call get_command_argument(i + 1, words(i))
            end do
            call parse_exec_args(words, trim(action) == 'run', parsed)
            if (parsed%help) then
                call print_command_help(trim(action))
                return
            end if
            if (len_trim(parsed%error) > 0) then
                write (error_unit, '(a)') 'fo '//trim(action)//': '//trim(parsed%error)
                stop 1
            end if
            if (parsed%target_index == 0) then
                call print_exec_usage(error_unit)
                stop 1
            end if
            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (error_unit, '(a)') 'fo: no fpm.toml or CMakeLists.txt found'
                stop 1
            end if
            scratch = .false.
            if (trim(action) == 'run' .and. &
                is_fortran_source(trim(parsed%target))) &
                inquire (file=trim(parsed%target), exist=scratch)

            call backend_profile(b, parsed%profile)
            all_flags = selected_profile_flags(b, parsed%profile, 'run')
            if (len_trim(parsed%flags) > 0) then
                if (len_trim(all_flags) > 0) then
                    all_flags = trim(all_flags)//' '//trim(parsed%flags)
                else
                    all_flags = trim(parsed%flags)
                end if
            end if

            if (scratch) then
                packed = ''
                n_args = 0
                do i = 1, n_words
                    if (parsed%to_program(i)) call argv_push(packed, n_args, trim(words(i)))
                end do
                call scratch_run(b, trim(parsed%target), all_flags, parsed%skip_build, &
                    trim(parsed%cwd), packed, n_args, exitcode)
                if (exitcode /= 0) call process_exit(exitcode)
                return
            end if

            call process_enter_toolchain()
            uses_model = exec_uses_cmake_model(b)
            if (uses_model) then
                ! The target is validated against the configured project model
                ! before anything is built, so an unknown name is reported as such.
                call make_tmpfile('fo-exec-configure', configure_log)
                call resolve_cmake_exec(b%cmake, parsed%target, all_flags, &
                    configure_log, bin_path, exists, configured, message)
                if (.not. configured) then
                    write (error_unit, '(a)') 'fo exec: CMake configure failed'
                    call report_build_result(configure_log)
                    call process_exit(1)
                end if
                call delete_tmpfile(configure_log)
                if (.not. exists) then
                    write (error_unit, '(a)') 'fo exec: '//message
                    call process_exit(1)
                end if
                ! Build only the requested target; the preset and configuration
                ! selected above are kept.
                if (allocated(b%cmake%build_targets)) deallocate (b%cmake%build_targets)
                allocate (character(len=len_trim(parsed%target)) :: &
                    b%cmake%build_targets(1))
                b%cmake%build_targets(1) = trim(parsed%target)
            end if

            if (.not. parsed%skip_build) then
                call make_tmpfile('fo-exec-build', build_log)
                if (trim(action) == 'run') then
                    call backend_build(b, exitcode, flags=all_flags, log_file=build_log, &
                        configured=uses_model)
                else if (exec_target_is_test(b, parsed%target)) then
                    selected_tests(1) = parsed%target
                    call backend_test_names(b, selected_tests, 1, exitcode, &
                        include_slow=.true., log_file=build_log, flags=all_flags, &
                        build_only=.true.)
                else
                    call backend_build(b, exitcode, flags=all_flags, log_file=build_log, &
                        with_tests= .not. exec_target_is_app(b, parsed%target), &
                        configured=uses_model)
                end if
                if (exitcode /= 0) then
                    write (error_unit, '(a)') 'fo exec: build failed'
                    call report_build_result(build_log)
                    call process_exit(1)
                end if
                call report_array_temporary_warnings(build_log)
                call delete_tmpfile(build_log)
            end if

            if (uses_model) then
                inquire (file=trim(bin_path), exist=exists)
            else
                call resolve_exec_target(b, parsed%target, bin_path, exists, &
                    flags=all_flags)
            end if
            if (b%kind == BACKEND_NATIVE .and. parsed%skip_build) &
                call report_other_builds(b%project_dir, all_flags, parsed%target, exists)
            if (.not. exists) then
                if (uses_model) then
                    write (error_unit, '(a)') 'fo exec: executable not built: '// &
                        trim(bin_path)
                else
                    write (error_unit, '(a)') &
                        'fo exec: no such target: '//trim(parsed%target)
                end if
                call process_exit(1)
            end if

            n_args = 0
            call argv_push(packed, n_args, trim(bin_path))
            do i = 1, n_words
                if (parsed%to_program(i)) call argv_push(packed, n_args, trim(words(i)))
            end do
            call process_restore_toolchain()
            ! Empty log_file makes the child inherit this terminal's stdout/stderr;
            ! timeout 0 means no limit (an interactive app may run arbitrarily long).
            call process_run_argv_logged(trim(parsed%cwd), packed, n_args, '', .false., &
                0, exitcode)
            if (exitcode /= 0) call process_exit(1)
        end subroutine cmd_exec

        subroutine report_other_builds(project_dir, flags, target, found)
            !! `fo exec --no-build` runs only the build made with the requested
            !! flags. Say so when builds with other flags exist: fail with the flags
            !! that select them if the requested build is missing, and otherwise
            !! note that they were not used.
            character(len=*), intent(in) :: project_dir, flags, target
            logical, intent(in) :: found
            character(len=512), allocatable :: labels(:)
            integer :: i, n_labels

            call native_other_builds(project_dir, flags, target, labels, n_labels)
            if (n_labels == 0) return
            if (found) then
                write (error_unit, '(a)') 'fo exec: note: running the '// &
                    flags_label(flags)//' build of '//trim(target)// &
                    '; it is also built with:'
            else
                write (error_unit, '(a)') 'fo exec: '//trim(target)// &
                    ' has no '//flags_label(flags)//' build; it is built with:'
            end if
            do i = 1, n_labels
                write (error_unit, '(a)') 'fo exec:   '//flags_label(labels(i))
            end do
            write (error_unit, '(a)') 'fo exec: pass the same --flag/--profile '// &
                'as the build to select one'
            flush (error_unit)
            if (.not. found) call process_exit(1)
        end subroutine report_other_builds

        function flags_label(flags) result(label)
            character(len=*), intent(in) :: flags
            character(len=:), allocatable :: label

            if (len_trim(flags) == 0) then
                label = 'default (no --flag)'
            else
                label = "--flag '"//trim(flags)//"'"
            end if
        end function flags_label

        subroutine check_output_mode(mode, ierr)
            integer, intent(out) :: mode, ierr

            character(len=256) :: arg
            integer :: i

            mode = 0
            ierr = 0
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                select case (trim(arg))
                case ('--json=compact')
                    mode = 1
                case ('--json=full')
                    mode = 2
                case default
                    ierr = 1
                    return
                end select
            end do
        end subroutine check_output_mode

        logical function has_arg(name)
            character(len=*), intent(in) :: name

            character(len=256) :: arg
            integer :: i

            has_arg = .false.
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                if (trim(arg) == trim(name)) then
                    has_arg = .true.
                    return
                end if
            end do
        end function has_arg

        subroutine cmd_changed()
            character(len=:), allocatable :: text, err_text
            integer :: exitcode

            call command_changed('.', text, err_text, exitcode)
            call emit_command(text, err_text, exitcode)
        end subroutine cmd_changed

        subroutine cmd_build()
            type(backend_t) :: b
            type(project_model_t) :: model
            character(len=:), allocatable :: model_message
            integer :: exitcode, model_error
            integer, allocatable :: cases(:)
            character(len=512) :: flags, build_log
            character(len=64) :: profile
            character(len=1024) :: all_flags

            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (error_unit, '(a)') 'fo: no fpm.toml or CMakeLists.txt found'
                stop 1
            end if

            call get_flags_arg(flags)
            call get_profile_arg(profile)
            call backend_profile(b, profile)
            all_flags = selected_profile_flags(b, profile, 'build')
            if (len_trim(flags) > 0) then
                if (len_trim(all_flags) > 0) then
                    all_flags = trim(all_flags)//' '//trim(flags)
                else
                    all_flags = trim(flags)
                end if
            end if
            call make_tmpfile('fo-build', build_log)
            ! --tests builds what every test case needs, slow ones included (fpm:
            ! all test programs; CMake: the plan targets of the model's cases), so
            ! `fo test --no-build` can run any of them afterwards.
            if (has_arg('--tests') .and. project_has_model(b) .and. &
                (b%kind == BACKEND_CMAKE .or. has_arg('--case'))) then
                call project_load(b, trim(all_flags), model, model_error, model_message)
                if (model_error /= 0) then
                    write (error_unit, '(a)') 'fo: '//model_message
                    if (model_error == 124 .or. model_error == 126) &
                        call process_exit(model_error)
                    call process_exit(1)
                end if
                call build_case_indices(model, cases)
                call project_build_cases(b, model, cases, trim(all_flags), build_log, &
                    exitcode)
            else
                call backend_build(b, exitcode, trim(all_flags), build_log, &
                    with_tests=has_arg('--tests'), include_slow=.true.)
            end if
            if (exitcode /= 0) then
                call report_build_result(build_log)
                if (exitcode == 124) call process_exit(124)
                call process_exit(1)
            end if
            call report_array_temporary_warnings(build_log)
            call delete_tmpfile(build_log)
            call report_private_fo_driver(b, all_flags)
        end subroutine cmd_build

        subroutine build_case_indices(model, cases)
            !! Cases named by `fo build --tests --case NAME` (repeatable) or
            !! scoped by -L/-LE/--layer (the `fo test` semantics), else every
            !! inventory case. An unknown name or layer is an error.
            type(project_model_t), intent(in) :: model
            integer, allocatable, intent(out) :: cases(:)
            type(model_request_t) :: request
            type(model_selection_t) :: selection
            character(len=1024) :: arg
            integer :: i, k, n
            integer, allocatable :: named(:), inventory(:), picked(:)
            logical :: scoped

            allocate (named(command_argument_count()))
            allocate (request%names(0), request%include_labels(0), &
                request%exclude_labels(0), request%layers(0))
            n = 0
            request%filter = ''
            request%all = has_arg('--all')
            do i = 2, command_argument_count() - 1
                call get_command_argument(i, arg)
                select case (trim(arg))
                case ('--case')
                    call get_command_argument(i + 1, arg)
                    k = model_find_case(model, trim(arg))
                    ! `exe::case` builds what its executable needs.
                    if (k == 0 .and. index(arg, '::') > 1) &
                        k = model_find_case(model, arg(1:index(arg, '::') - 1))
                    if (k == 0) then
                        write (error_unit, '(a)') 'fo: unknown test case: '//trim(arg)
                        call process_exit(1)
                    end if
                    n = n + 1
                    named(n) = k
                    call append_request_string(request%names, arg)
                case ('-L', '--label')
                    call get_command_argument(i + 1, arg)
                    call append_request_string(request%include_labels, arg)
                case ('-LE', '--exclude-label')
                    call get_command_argument(i + 1, arg)
                    call append_request_string(request%exclude_labels, arg)
                case ('--layer')
                    call get_command_argument(i + 1, arg)
                    call append_request_string(request%layers, arg)
                case ('-E', '--filter')
                    call get_command_argument(i + 1, arg)
                    request%filter = trim(arg)
                end select
            end do
            scoped = size(request%include_labels) + size(request%exclude_labels) + &
                size(request%layers) > 0 .or. len(request%filter) > 0
            if (.not. scoped) then
                if (n == 0) then
                    call project_inventory_cases(model, cases)
                else
                    cases = named(:n)
                end if
                return
            end if
            call model_select(model, request, selection)
            if (selection%status /= SELECT_OK .and. selection%status /= SELECT_EMPTY) then
                write (error_unit, '(a)') 'fo: '//selection%message
                call process_exit(1)
            end if
            ! Cases the campaign may run: not preset-filtered, not explicit-only.
            call project_inventory_cases(model, inventory)
            allocate (picked(size(selection%cases)))
            n = 0
            do i = 1, size(selection%cases)
                if (.not. any(inventory == selection%cases(i))) cycle
                n = n + 1
                picked(n) = selection%cases(i)
            end do
            allocate (cases(n))
            cases = picked(:n)
            if (n == 0) then
                write (error_unit, '(a)') 'fo: the scope selects no test case'
                call process_exit(1)
            end if
        end subroutine build_case_indices

        subroutine report_private_fo_driver(b, request_flags)
            ! A self-build already creates its current driver inside this
            ! worktree. Advertise that exact path so callers can run it directly;
            ! only `fo install` publishes into an installation prefix.
            type(backend_t), intent(in) :: b
            character(len=*), intent(in) :: request_flags
            character(len=8) :: disabled
            character(len=1024) :: private_driver
            integer(c_long_long) :: mtime_ns, file_size
            integer :: env_status
            logical :: here

            call get_environment_variable('FO_DISABLE_SELF_REFRESH', disabled, &
                status=env_status)
            if (env_status == 0 .and. trim(disabled) == '1') return
            if (b%kind /= BACKEND_NATIVE) return
            inquire (file=trim(b%project_dir)//'/src/build/fo_build_backend.f90', &
                exist=here)
            if (.not. here) return
            private_driver = native_output_dir(b%project_dir, request_flags, 'app')// &
                '/fo'
            call fs_stat(trim(private_driver), mtime_ns, file_size, here)
            if (here .and. file_size > 0) write (output_unit, '(a,a)') &
                'fo: worktree driver ready: ', trim(private_driver)
        end subroutine report_private_fo_driver

        subroutine report_array_temporary_warnings(build_log)
            character(len=*), intent(in) :: build_log
            type(diagnostic_t), allocatable :: warnings(:)
            integer, parameter :: MAX_BUILD_WARNINGS = 4096
            integer :: i, n_warnings
            logical :: exists

            inquire (file=trim(build_log), exist=exists)
            if (.not. exists) return
            allocate (warnings(MAX_BUILD_WARNINGS))
            call array_temporary_warnings_from_log(build_log, warnings, n_warnings)
            do i = 1, n_warnings
                if (len_trim(warnings(i)%file) > 0) then
                    write (error_unit, '(a,a,a,i0,a,i0,a,a)') 'fo: warning: ', &
                        trim(warnings(i)%file), ':', warnings(i)%line, ':', &
                        warnings(i)%column, ': ', trim(warnings(i)%message)
                else
                    write (error_unit, '(a,a)') 'fo: warning: ', &
                        trim(warnings(i)%message)
                end if
            end do
            if (n_warnings == MAX_BUILD_WARNINGS) write (error_unit, '(a)') &
                'fo: warning: additional array-temporary diagnostics were truncated'
        end subroutine report_array_temporary_warnings

        subroutine cmd_lock()
            type(backend_t) :: b
            integer :: ierr
            character(len=512) :: flags
            character(len=64) :: profile
            character(len=1024) :: all_flags

            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (error_unit, '(a)') 'fo: no fpm.toml or CMakeLists.txt found'
                stop 1
            end if

            call get_flags_arg(flags)
            call get_profile_arg(profile)
            call backend_profile(b, profile)
            all_flags = selected_profile_flags(b, profile, 'build')
            if (len_trim(flags) > 0) then
                if (len_trim(all_flags) > 0) then
                    all_flags = trim(all_flags)//' '//trim(flags)
                else
                    all_flags = trim(flags)
                end if
            end if

            call lock_write(trim(b%project_dir), all_flags, ierr)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo: lock failed'
                stop 1
            end if
            write (output_unit, '(a)') 'wrote fo.lock'
        end subroutine cmd_lock

        subroutine report_build_result(build_log)
            !! Print the best compiler diagnostic from a failed build's log, with the
            !! source location and the log path for the full output.
            character(len=*), intent(in) :: build_log
            type(diagnostic_t) :: diag
            character(len=32) :: lnum

            call diagnostic_from_log('build', build_log, 'fo build', diag)
            write (error_unit, '(a,a)') 'fo: build failed: ', trim(diag%message)
            if (len_trim(diag%file) > 0) then
                write (lnum, '(i0)') diag%line
                write (error_unit, '(a,a,a,a)') 'fo: at: ', trim(diag%file), ':', &
                    trim(lnum)
            end if
            if (len_trim(diag%hint) > 0) then
                write (error_unit, '(a,a)') 'fo: hint: ', trim(diag%hint)
            end if
            write (error_unit, '(a,a)') 'fo: full log: ', trim(build_log)
        end subroutine report_build_result

        subroutine get_flags_arg(flags)
            character(len=*), intent(out) :: flags
            character(len=256) :: arg
            integer :: i

            flags = ''
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                if (trim(arg) == '--flag' .and. i < command_argument_count()) then
                    call get_command_argument(i + 1, flags)
                    return
                end if
            end do
        end subroutine get_flags_arg

        subroutine get_profile_arg(profile)
            character(len=*), intent(out) :: profile
            character(len=256) :: arg
            integer :: i

            profile = ''
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                select case (trim(arg))
                case ('--debug')
                    profile = 'debug'
                case ('--asan')
                    profile = 'asan'
                case ('--release')
                    profile = 'release'
                case ('--profile')
                    if (i < command_argument_count()) &
                        call get_command_argument(i + 1, profile)
                case ('--features')
                    if (i < command_argument_count()) then
                        call get_command_argument(i + 1, arg)
                        profile = '+'//trim(arg)
                    end if
                end select
                if (index(trim(arg), '--profile=') == 1) profile = trim(arg(11:))
                if (index(trim(arg), '--features=') == 1) profile = '+'//trim(arg(12:))
            end do
        end subroutine get_profile_arg

        function selected_profile_flags(b, profile, kind) result(flags)
            !! Compiler flags of the selected profile, after exporting the
            !! profile or `+feature,list` for fpm manifest features. A profile
            !! the manifest defines replaces fo's built-in profile flags.
            use fo_fpm_config, only: fpm_feature_select, fpm_profile_known, &
                fpm_profile_flags_replaced
            type(backend_t), intent(in) :: b
            character(len=*), intent(in) :: profile, kind
            character(len=:), allocatable :: flags
            logical :: manifest

            manifest = .false.
            if (b%kind == BACKEND_NATIVE) &
                inquire (file=trim(b%project_dir)//'/fpm.toml', exist=manifest)
            if (manifest) call fpm_feature_select(trim(profile), trim(b%project_dir))
            if (len_trim(profile) > 0) then
                if (profile(1:1) == '+') then
                    if (.not. manifest) then
                        write (error_unit, '(a)') 'fo: --features needs an fpm.toml project'
                        stop 1
                    end if
                    flags = trim(profile_flags(''))
                    return
                end if
                if (len_trim(profile_flags(profile)) == 0) then
                    if (.not. manifest .or. &
                        .not. fpm_profile_known(trim(b%project_dir), trim(profile))) then
                        write (error_unit, '(a)') 'fo: unknown '//kind//' profile: '// &
                            trim(profile)
                        stop 1
                    end if
                end if
            end if
            if (manifest) then
                if (fpm_profile_flags_replaced(trim(b%project_dir), trim(profile))) then
                    flags = ''
                    return
                end if
            end if
            flags = trim(profile_flags(profile))
        end function selected_profile_flags

        subroutine cmd_test()
            type(backend_t) :: b
            integer :: exitcode, ierr, i, n_arg_names
            integer :: random_count, random_seed, clock_count
            integer :: argument_status, eq
            logical :: only_changed, include_all, verbose, use_json, skip_next, registered_only
            logical :: json_full, quiet
            logical :: end_options, flags_seen, list_mode, filtered, no_build
            logical :: run_built
            logical :: strict_flaky
            integer :: retries, durations
            type(string_t), allocatable :: widen_reasons(:)
            type(model_request_t) :: request
            type(model_selection_t) :: selection
            type(project_model_t) :: model
            character(len=:), allocatable :: text, message
            character(len=1024) :: arg
            character(len=1024), allocatable :: test_names(:), random_candidates(:)
            character(len=512) :: test_log, flags
            character(len=64) :: profile
            character(len=1024) :: all_flags
            character(len=:), allocatable :: filter_text, partition_text, junit_path
            logical :: rerun, no_cache
            integer :: partition_kind
            integer :: part, parts
            character(len=64), allocatable :: digests(:)
            character(len=:), allocatable :: cases_path
            type(string_t), allocatable :: listed_names(:), listed_digests(:)
            integer, allocatable :: changed(:)
            character(len=:), allocatable :: targets_json
            integer(8), allocatable :: listed_cpu(:), listed_peak(:)

            call reserve(test_names, command_argument_count())
            filter_text = ''
            partition_text = ''
            junit_path = ''
            cases_path = ''
            rerun = env_flag('FO_TEST_RERUN')
            no_cache = .false.
            only_changed = .false.
            include_all = .false.
            registered_only = .false.
            verbose = .false.
            use_json = .false.
            json_full = .false.
            quiet = .false.
            flags = ''
            profile = ''
            flags_seen = .false.
            n_arg_names = 0
            random_count = 0
            random_seed = 0
            skip_next = .false.
            end_options = .false.
            list_mode = .false.
            no_build = .false.
            strict_flaky = .false.
            retries = -1
            durations = 0
            allocate (request%include_labels(0), request%exclude_labels(0), &
                request%layers(0))
            do i = 2, command_argument_count()
                call get_command_argument(i, arg, status=argument_status)
                if (argument_status /= 0) then
                    write (error_unit, '(a)') &
                        'fo: test argument exceeds the 1024-character bound'
                    call process_exit(2)
                end if
                if (skip_next) then
                    skip_next = .false.
                    cycle
                end if
                if (end_options) then
                    n_arg_names = n_arg_names + 1
                    test_names(n_arg_names) = trim(arg)
                    cycle
                end if
                if (trim(arg) == '--') then
                    end_options = .true.
                    cycle
                end if
                if (index(trim(arg), '--profile=') == 1) then
                    if (len_trim(arg) <= 10) call test_usage_error('--profile needs NAME')
                    profile = arg(11:)
                    cycle
                end if
                eq = index(arg, '=')
                if (eq > 2 .and. arg(1:2) == '--') then
                    select case (arg(1:eq - 1))
                    case ('--label')
                        if (len_trim(arg) <= eq) call test_usage_error('--label needs RE')
                        call append_request_string(request%include_labels, arg(eq + 1:))
                        cycle
                    case ('--exclude-label')
                        if (len_trim(arg) <= eq) &
                            call test_usage_error('--exclude-label needs RE')
                        call append_request_string(request%exclude_labels, arg(eq + 1:))
                        cycle
                    case ('--layer')
                        if (len_trim(arg) <= eq) call test_usage_error('--layer needs NAME')
                        call append_request_string(request%layers, arg(eq + 1:))
                        cycle
                    case ('--filter')
                        if (len_trim(arg) <= eq) call test_usage_error('--filter needs EXPR')
                        filter_text = trim(arg(eq + 1:))
                        cycle
                    case ('--junit')
                        if (len_trim(arg) <= eq) call test_usage_error('--junit needs PATH')
                        junit_path = trim(arg(eq + 1:))
                        cycle
                    case ('--cases')
                        if (len_trim(arg) <= eq) call test_usage_error('--cases needs FILE')
                        cases_path = trim(arg(eq + 1:))
                        cycle
                    case ('--partition')
                        if (len_trim(arg) <= eq) &
                            call test_usage_error('--partition needs hash:K/N, '// &
                                'count:K/N or cost:K/N')
                        partition_text = trim(arg(eq + 1:))
                        cycle
                    end select
                end if
                select case (trim(arg))
                case ('--flag')
                    if (i >= command_argument_count()) &
                        call test_usage_error('--flag needs FLAGS')
                    if (.not. flags_seen) call get_command_argument(i + 1, flags)
                    flags_seen = .true.
                    skip_next = .true.
                case ('--profile')
                    if (i >= command_argument_count()) &
                        call test_usage_error('--profile needs NAME')
                    call get_command_argument(i + 1, profile)
                    if (len_trim(profile) == 0) call test_usage_error('--profile needs NAME')
                    skip_next = .true.
                case ('--features')
                    if (i >= command_argument_count()) &
                        call test_usage_error('--features needs LIST')
                    call get_command_argument(i + 1, arg)
                    if (len_trim(arg) == 0) call test_usage_error('--features needs LIST')
                    profile = '+'//trim(arg)
                    skip_next = .true.
                case ('--random')
                    if (i >= command_argument_count()) &
                        call test_usage_error('--random needs N')
                    call get_command_argument(i + 1, arg)
                    read (arg, *, iostat=ierr) random_count
                    if (ierr /= 0 .or. random_count < 1) &
                        call test_usage_error('invalid --random N')
                    skip_next = .true.
                case ('--seed')
                    if (i >= command_argument_count()) &
                        call test_usage_error('--seed needs S')
                    call get_command_argument(i + 1, arg)
                    read (arg, *, iostat=ierr) random_seed
                    if (ierr /= 0) call test_usage_error('invalid --seed S')
                    skip_next = .true.
                case ('-L', '--label')
                    call test_option_value(i, '--label needs RE', arg)
                    call append_request_string(request%include_labels, arg)
                    skip_next = .true.
                case ('-LE', '--exclude-label')
                    call test_option_value(i, '--exclude-label needs RE', arg)
                    call append_request_string(request%exclude_labels, arg)
                    skip_next = .true.
                case ('--layer')
                    call test_option_value(i, '--layer needs NAME', arg)
                    call append_request_string(request%layers, arg)
                    skip_next = .true.
                case ('-E', '--filter')
                    call test_option_value(i, '--filter needs EXPR', arg)
                    filter_text = trim(arg)
                    skip_next = .true.
                case ('--junit')
                    call test_option_value(i, '--junit needs PATH', arg)
                    junit_path = trim(arg)
                    skip_next = .true.
                case ('--cases')
                    call test_option_value(i, '--cases needs FILE', arg)
                    cases_path = trim(arg)
                    skip_next = .true.
                case ('--partition')
                    call test_option_value(i, '--partition needs hash:K/N, count:K/N '// &
                        'or cost:K/N', arg)
                    partition_text = trim(arg)
                    skip_next = .true.
                case ('--rerun')
                    rerun = .true.
                case ('--no-cache')
                    no_cache = .true.
                case ('--list')
                    list_mode = .true.
                case ('--strict-flaky')
                    strict_flaky = .true.
                case ('--retries')
                    call test_option_value(i, '--retries needs N', arg)
                    read (arg, *, iostat=ierr) retries
                    if (ierr /= 0 .or. retries < 0) &
                        call test_usage_error('invalid --retries N')
                    skip_next = .true.
                case ('--durations')
                    call test_option_value(i, '--durations needs N', arg)
                    read (arg, *, iostat=ierr) durations
                    if (ierr /= 0 .or. durations < 0) &
                        call test_usage_error('invalid --durations N')
                    skip_next = .true.
                case ('--no-build')
                    no_build = .true.
                case ('--only-changed')
                    only_changed = .true.
                case ('--since')
                    ! Changes since REF, such as a landing's base, instead of
                    ! the working tree's against HEAD.
                    call test_option_value(i, '--since needs REF', arg)
                    call project_set_changed_base(trim(arg))
                    only_changed = .true.
                    skip_next = .true.
                case ('--all')
                    include_all = .true.
                case ('--registered-only')
                    registered_only = .true.
                case ('--verbose')
                    verbose = .true.
                case ('--json', '--json=compact')
                    use_json = .true.
                case ('--json=full')
                    use_json = .true.
                    json_full = .true.
                case ('--quiet', '--summary')
                    quiet = .true.
                case ('--debug')
                    profile = 'debug'
                case ('--release')
                    profile = 'release'
                case ('--asan')
                    profile = 'asan'
                case ('-h', '--help')
                    call print_test_usage()
                    return
                case default
                    if (arg(1:1) == '-') &
                        call test_usage_error('unknown option: '//trim(arg))
                    n_arg_names = n_arg_names + 1
                    test_names(n_arg_names) = trim(arg)
                end select
            end do
            call test_set_retry_options(retries, strict_flaky)
            call test_results_set_durations(durations)
            ! Agent-facing and summary modes get the report only, no live lines.
            if (use_json .or. quiet) call progress_suppress(.true.)

            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (error_unit, '(a)') 'fo: no fpm.toml or CMakeLists.txt found'
                stop 1
            end if
            call backend_profile(b, profile)
            all_flags = selected_profile_flags(b, profile, 'test')
            if (len_trim(flags) > 0) then
                if (len_trim(all_flags) > 0) then
                    all_flags = trim(all_flags)//' '//trim(flags)
                else
                    all_flags = trim(flags)
                end if
            end if

            filtered = size(request%include_labels) > 0 .or. &
                size(request%exclude_labels) > 0 .or. size(request%layers) > 0 .or. &
                len(filter_text) > 0
            if (len(partition_text) > 0) then
                call partition_parse(partition_text, partition_kind, part, parts, ierr, message)
                if (ierr /= 0) call test_usage_error(message)
            end if
            if (random_count > 0) then
                if (filtered .or. list_mode .or. only_changed) then
                    write (error_unit, '(a)') 'fo test: --random conflicts with '// &
                        '-L, -LE, --layer, --list and --only-changed'
                    stop 1
                end if
                if (n_arg_names > 0) then
                    write (error_unit, '(a)') &
                        'fo test: --random conflicts with names or --only-changed'
                    stop 1
                end if
            end if

            if (.not. project_has_model(b)) then
                ! Frozen FO_CMAKE_NATIVE route: no project model, the CTest
                ! registry is authoritative and a no-match is rejected by the run.
                if (filtered .or. list_mode .or. only_changed .or. random_count > 0 .or. &
                    len(partition_text) > 0) then
                    write (error_unit, '(a)') 'fo test: -L, -LE, --layer, -E, --list, '// &
                        '--random, --partition and --only-changed need the '// &
                        'project model '// &
                        '(unsupported with FO_CMAKE_NATIVE)'
                    stop 1
                end if
                call make_tmpfile('fo-test', test_log)
                if (n_arg_names > 0) then
                    call backend_test_names(b, test_names, n_arg_names, exitcode, &
                        include_all, test_log, flags=all_flags, no_build=no_build)
                else
                    call backend_test(b, exitcode, include_all, test_log, &
                        flags=all_flags, no_build=no_build)
                end if
                call report_test_result(exitcode, test_log, &
                    (n_arg_names == 0 .and. .not. verbose) .or. quiet, use_json, &
                    require_results=n_arg_names > 0, json_full=json_full, &
                    full_text=verbose, project_dir=b%project_dir)
                call delete_tmpfile(test_log)
                return
            end if

            ! One selection path for every backend, CLI and MCP: load the project
            ! model (CMake is configured, nothing is built), select, run the exact
            ! cases. The model applies the default exclusions and --all.
            if (len(cases_path) > 0) then
                if (n_arg_names > 0 .or. only_changed .or. random_count > 0 .or. &
                    list_mode) call test_usage_error('--cases conflicts with names, '// &
                    '--only-changed, --random and --list')
                call cases_from_list(cases_path, test_names, n_arg_names, &
                    listed_names, listed_digests)
                include_all = .true.
                if (n_arg_names == 0) then
                    ! No names would select every case; an empty list runs none.
                    call report_nothing_run(0, use_json, json_full, junit_path)
                    return
                end if
            end if
            allocate (request%names(n_arg_names))
            do i = 1, n_arg_names
                request%names(i)%s = trim(test_names(i))
            end do
            request%all = include_all
            request%registered_only = registered_only
            request%filter = filter_text
            call project_select(b, all_flags, request, only_changed, model, selection, &
                widen_reasons, ierr, message, configured=no_build)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo: '//message
                if (len(cases_path) > 0 .and. use_json) write (output_unit, '(a)') &
                    '{"tests":[],"exit_code":1,"error":"'// &
                    json_escape_string(message)//'"}'
                stop 1
            end if
            do i = 1, size(widen_reasons)
                write (error_unit, '(a)') 'fo: affected selection widened: '// &
                    widen_reasons(i)%s
            end do
            if (registered_only) then
                do i = 1, size(selection%unknown)
                    write (error_unit, '(a)') 'fo: not registered in this build, skipped: '// &
                        selection%unknown(i)%s
                end do
            end if
            run_built = .false.
            if (.not. only_changed .and. random_count == 0 .and. &
                selection%status /= SELECT_EMPTY) then
                ! Executables that list their cases are selected, cached and run
                ! as cases; --list shows the cases of the executables already built.
                call project_list_expand(b, all_flags, request, model, selection, &
                    ierr, message, build= .not. list_mode .and. .not. no_build, &
                    built=run_built)
                if (ierr /= 0) then
                    write (error_unit, '(a)') 'fo: '//message
                    stop 1
                end if
            end if
            if (random_count > 0) then
                ! Candidates are the model's default selection.
                call reserve(random_candidates, size(selection%cases))
                call reserve(test_names, size(selection%cases))
                do i = 1, size(selection%cases)
                    random_candidates(i) = model%cases(selection%cases(i))%name
                end do
                if (random_seed == 0) then
                    call system_clock(clock_count)
                    random_seed = clock_count
                end if
                call select_random_tests(random_candidates, size(selection%cases), &
                    random_count, random_seed, test_names, n_arg_names)
                if (n_arg_names == 0) then
                    write (error_unit, '(a)') 'fo: no eligible tests for --random'
                    if (.not. include_all) then
                        write (error_unit, '(a)') 'fo: use --all to include slow tests'
                    end if
                    stop 1
                end if
                write (error_unit, '(a,i0,a,i0,a)') &
                    'fo: random seed ', random_seed, ' selected ', n_arg_names, &
                    ' test(s)'
                selection%cases = [(model_find_case(model, trim(test_names(i))), &
                    i=1, n_arg_names)]
            end if
            if (len(partition_text) > 0 .and. selection%status /= SELECT_EMPTY) &
                call narrow_to_partition(model, selection, partition_kind, part, parts)
            ! After the partition: a changed case is reported in its part only.
            allocate (changed(0))
            if (len(cases_path) > 0) call drop_changed_cases(b, model, selection, &
                all_flags, listed_names, listed_digests, digests, changed, &
                quiet=use_json)
            if (list_mode) then
                if (use_json) then
                    call test_case_digests(b, model, all_flags, digests)
                    call recorded_costs(model, trim(b%project_dir), listed_cpu, &
                        listed_peak)
                    call project_list_json(model, selection, text, digests, &
                        listed_cpu, listed_peak)
                else
                    call project_list_text(model, selection, text)
                end if
                write (output_unit, '(a)') text
                return
            end if
            if (selection%status == SELECT_EMPTY) then
                if (registered_only) then
                    write (output_unit, '(a)') 'no registered test to run'
                    return
                end if
                if (only_changed) then
                    write (output_unit, '(a)') 'no affected tests'
                    return
                end if
                if (model%n_cases == 0 .and. n_arg_names == 0 .and. .not. filtered) then
                    write (output_unit, '(a)') 'fo: project registers no tests'
                    return
                end if
                write (error_unit, '(a)') 'fo: '//selection%message
                stop 1
            end if
            if (size(changed) > 0 .and. size(selection%cases) == 0) then
                ! Nothing is left to run; --json still reports the cases.
                if (use_json) call report_nothing_run(1, use_json, json_full, &
                    junit_path, model, digests, changed)
                call process_exit(1)
            end if
            if (size(selection%cases) == 0 .and. len(cases_path) > 0 .and. use_json) then
                ! No listed case in this partition: an empty report.
                call report_nothing_run(0, use_json, json_full, junit_path)
                return
            end if
            call make_tmpfile('fo-test', test_log)
            if (size(selection%cases) == 0) then
                ! Nothing in this partition; the report is empty and succeeds.
                if (len(junit_path) > 0) call write_junit(junit_path, test_log)
                write (output_unit, '(a)') 'no tests in partition '//trim(partition_text)
                call delete_tmpfile(test_log)
                return
            end if
            targets_json = ''
            if (len(cases_path) > 0 .and. use_json) then
                ! The planner sees which targets the listed cases build.
                call project_list_json(model, selection, text)
                call json_object_member(text, 'targets', targets_json, i, ierr)
            else if (len(cases_path) > 0) then
                call project_list_text(model, selection, text)
                i = index(text, 'plan targets:')
                if (i > 0) write (output_unit, '(a)') &
                    text(i:i + index(text(i:), new_line('a')) - 2)
            end if
            ! The expansion has just built every selected executable.
            run_built = run_built .or. no_build
            if (no_cache) then
                call project_run_cases(b, model, selection%cases, all_flags, run_built, &
                    test_log, exitcode, selection)
            else
                call test_cache_run(b, model, selection%cases, all_flags, run_built, &
                    test_log, exitcode, rerun .or. random_count > 0, selection, digests, &
                    may_be_stale=no_build)
            end if
            if (size(changed) > 0 .and. use_json) exitcode = 1
            call report_test_result(exitcode, test_log, &
                (random_count == 0 .and. n_arg_names == 0 .and. .not. filtered .and. &
                .not. verbose .and. .not. only_changed) .or. quiet, use_json, &
                require_results=.true., json_full=json_full, full_text=verbose, &
                junit_path=junit_path, project_dir=b%project_dir, model=model, &
                digests=digests, changed=changed, targets_json=targets_json, &
                listed=len(cases_path) > 0, expected=selection%cases)
            call delete_tmpfile(test_log)
            if (size(changed) > 0) call process_exit(1)
        end subroutine cmd_test

        subroutine report_nothing_run(status, use_json, json_full, junit_path, &
                model, digests, changed)
            !! The report of a case list of which no case runs: empty, or its
            !! changed cases only. Nothing is built and no log is kept.
            integer, intent(in) :: status
            logical, intent(in) :: use_json, json_full
            character(len=*), intent(in) :: junit_path
            type(project_model_t), intent(in), optional :: model
            character(len=64), allocatable, intent(in), optional :: digests(:)
            integer, intent(in), optional :: changed(:)
            character(len=512) :: empty_log
            integer :: unit, code

            call make_tmpfile('fo-test', empty_log)
            open (newunit=unit, file=trim(empty_log), status='replace')
            close (unit)
            code = status
            call report_test_result(code, empty_log, .true., use_json, &
                json_full=json_full, junit_path=junit_path, model=model, &
                digests=digests, changed=changed, targets_json='[]')
            call delete_tmpfile(empty_log)
        end subroutine report_nothing_run

        subroutine recorded_costs(model, project_dir, cpu_ms, peak_kb)
            !! The last recorded CPU time and peak memory of every model case
            !! from the test index; -1 where none is recorded.
            use fo_test_index, only: test_index_t, test_index_dir, test_index_load, &
                test_index_find
            type(project_model_t), intent(in) :: model
            character(len=*), intent(in) :: project_dir
            integer(8), allocatable, intent(out) :: cpu_ms(:), peak_kb(:)
            type(test_index_t) :: recorded
            integer :: k, j

            allocate (cpu_ms(model%n_cases), peak_kb(model%n_cases), source=-1_8)
            call test_index_load(test_index_dir(model, project_dir), recorded)
            if (.not. allocated(recorded%cpu_ms)) return
            do k = 1, model%n_cases
                j = test_index_find(recorded, model%cases(k)%name)
                if (j == 0) cycle
                cpu_ms(k) = recorded%cpu_ms(j)
                peak_kb(k) = recorded%peak_kb(j)
            end do
        end subroutine recorded_costs

        subroutine cases_from_list(path, names, n_names, listed_names, listed_digests)
            !! The cases of a `fo test --list --json` object as exact names.
            character(len=*), intent(in) :: path
            character(len=1024), allocatable, intent(inout) :: names(:)
            integer, intent(out) :: n_names
            type(string_t), allocatable, intent(out) :: listed_names(:), listed_digests(:)
            character(len=:), allocatable :: text, message
            integer :: ierr, k

            call case_list_read(path, text, ierr, message)
            if (ierr == 0) call case_list_parse(text, listed_names, listed_digests, &
                ierr, message)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo test: '//message
                stop 1
            end if
            n_names = size(listed_names)
            if (allocated(names)) deallocate (names)
            allocate (names(max(1, n_names)))
            do k = 1, n_names
                if (len(listed_names(k)%s) > len(names(k))) &
                    call test_usage_error('case name exceeds 1024 characters')
                names(k) = listed_names(k)%s
            end do
        end subroutine cases_from_list

        subroutine drop_changed_cases(b, model, selection, flags, listed_names, &
                listed_digests, current, changed, quiet)
            !! A listed case whose input closure digest now differs from the
            !! listed one is not run: it is reported CHANGED and makes the
            !! command fail, so a scheduler replans instead of reading a
            !! verdict for inputs it did not plan. current: the digest of
            !! every model case now; changed: the model cases not run.
            type(backend_t), intent(inout) :: b
            type(project_model_t), intent(in) :: model
            type(model_selection_t), intent(inout) :: selection
            character(len=*), intent(in) :: flags
            type(string_t), intent(in) :: listed_names(:), listed_digests(:)
            character(len=64), allocatable, intent(out) :: current(:)
            integer, allocatable, intent(out) :: changed(:)
            !! The caller reports the changed cases itself (--json).
            logical, intent(in) :: quiet
            logical, allocatable :: keep(:)
            integer :: k, c, j

            allocate (changed(0))
            if (.not. allocated(selection%cases)) return
            call test_case_digests(b, model, flags, current)
            allocate (keep(size(selection%cases)))
            keep = .true.
            do k = 1, size(selection%cases)
                c = selection%cases(k)
                do j = 1, size(listed_names)
                    if (listed_names(j)%s /= model%cases(c)%name) cycle
                    if (len(listed_digests(j)%s) == 0) exit
                    if (listed_digests(j)%s == trim(current(c))) exit
                    keep(k) = .false.
                    changed = [changed, c]
                    if (.not. quiet) write (output_unit, '(a)') &
                        'CHANGED '//model%cases(c)%name
                    exit
                end do
            end do
            selection%cases = pack(selection%cases, keep)
        end subroutine drop_changed_cases

        subroutine narrow_to_partition(model, selection, kind, part, parts)
            !! Keep the selected cases of partition part of parts (--partition).
            !! The cost of a case is its declared time limit (CTest TIMEOUT,
            !! else fo's budget for a slow or a regular case) times the
            !! processors it declares: known from the build description
            !! alone, so every runner of a split run computes the same parts.
            use fo_test_budget, only: test_budget_seconds
            type(project_model_t), intent(in) :: model
            type(model_selection_t), intent(inout) :: selection
            integer, intent(in) :: kind
            integer, intent(in) :: part, parts
            type(string_t), allocatable :: names(:)
            logical, allocatable :: keep(:)
            integer(int64), allocatable :: costs(:)
            integer :: k

            allocate (names(size(selection%cases)), keep(size(selection%cases)))
            allocate (costs(size(selection%cases)))
            do k = 1, size(names)
                associate (c => model%cases(selection%cases(k)))
                    names(k)%s = c%name
                    costs(k) = attr_number(c, 'TIMEOUT')
                    if (costs(k) <= 0) costs(k) = test_budget_seconds(slow=has_label(c, 'slow'))
                    costs(k) = costs(k)*max(1_int64, attr_number(c, 'PROCESSORS'))
                end associate
            end do
            call partition_keep(kind, part, parts, names, keep, costs)
            selection%cases = pack(selection%cases, keep)
        end subroutine narrow_to_partition

        integer(int64) function attr_number(c, key) result(value)
            !! The whole seconds or count of property key; 0 when absent.
            type(model_case_t), intent(in) :: c
            character(len=*), intent(in) :: key
            real(real64) :: x
            integer :: a, ios

            value = 0
            if (.not. allocated(c%attrs)) return
            do a = 1, size(c%attrs)
                if (c%attrs(a)%key /= key) cycle
                read (c%attrs(a)%value, *, iostat=ios) x
                if (ios == 0 .and. x > 0) value = ceiling(x, int64)
                return
            end do
        end function attr_number

        logical function has_label(c, label) result(found)
            type(model_case_t), intent(in) :: c
            character(len=*), intent(in) :: label
            integer :: j

            found = .false.
            if (.not. allocated(c%labels)) return
            do j = 1, size(c%labels)
                if (c%labels(j)%s == label) found = .true.
            end do
        end function has_label

        subroutine write_junit(path, log_file)
            !! JUnit XML of the results in log_file; a failed write is an error.
            character(len=*), intent(in) :: path, log_file
            type(test_result_entry_t), allocatable :: entries(:)
            integer :: n_entries, ierr

            call parse_test_results(log_file, entries, n_entries, ierr)
            if (ierr /= 0) n_entries = 0
            call junit_write(path, entries, n_entries, log_file, ierr, &
                test_strict_flaky())
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo: cannot write JUnit report '//path
                call process_exit(2)
            end if
        end subroutine write_junit

        subroutine test_option_value(i, message, value)
            integer, intent(in) :: i
            character(len=*), intent(in) :: message
            character(len=*), intent(out) :: value

            value = ''
            if (i >= command_argument_count()) call test_usage_error(message)
            call get_command_argument(i + 1, value)
            if (len_trim(value) == 0) call test_usage_error(message)
        end subroutine test_option_value

        subroutine append_request_string(list, value)
            type(string_t), allocatable, intent(inout) :: list(:)
            character(len=*), intent(in) :: value
            type(string_t), allocatable :: grown(:)
            integer :: n

            n = size(list)
            allocate (grown(n + 1))
            if (n > 0) grown(1:n) = list
            grown(n + 1)%s = trim(value)
            call move_alloc(grown, list)
        end subroutine append_request_string

        subroutine test_usage_error(message)
            character(len=*), intent(in) :: message

            write (error_unit, '(a)') 'fo test: '//trim(message)
            call print_test_usage(error_unit)
            stop 2
        end subroutine test_usage_error


        logical function env_flag(name) result(on)
            !! True when the environment variable is set to a truthy 1.
            character(len=*), intent(in) :: name

            character(len=64) :: value
            integer :: length

            call get_environment_variable(name, value, length)
            on = length > 0 .and. trim(value) == '1'
        end function env_flag

        subroutine report_test_result(exitcode, test_log, summary_mode, use_json, &
                require_results, json_full, full_text, junit_path, project_dir, &
                model, digests, changed, targets_json, listed, expected)
            !! One report for a run: compact JSON by default for --json, the legacy
            !! full JSON for --json=full, and human text that ends in the verdict
            !! line. Failure output is excerpted unless full_text (--verbose).
            !! JSON only: digests (one per model case) gives each result its
            !! input closure digest, changed (model cases) adds a CHANGED
            !! result per case, targets_json (an array) the targets built.
            !! With listed (a --cases run) every case of expected (model
            !! cases) that left no result is reported UNTESTED.
            integer, intent(inout) :: exitcode
            character(len=*), intent(in) :: test_log
            logical, intent(in) :: summary_mode
            logical, intent(in) :: use_json
            logical, intent(in), optional :: require_results, json_full, full_text
            character(len=*), intent(in), optional :: junit_path
            character(len=*), intent(in), optional :: project_dir
            type(project_model_t), intent(in), optional :: model
            character(len=64), allocatable, intent(in), optional :: digests(:)
            integer, intent(in), optional :: changed(:)
            character(len=*), intent(in), optional :: targets_json
            logical, intent(in), optional :: listed
            integer, intent(in), optional :: expected(:)

            type(test_result_entry_t), allocatable :: entries(:), with_changed(:)
            integer, allocatable :: absent(:)
            integer :: n_entries, parse_ierr, c
            character(len=:), allocatable :: json_output, human_output
            logical :: compact, bounded
            type(diagnostic_t) :: diag
            character(len=:), allocatable :: failed_tests(:)
            integer :: n_failed_tests, i
            character(len=8) :: exit_out
            character(len=16) :: secs_out

            call parse_test_results(test_log, entries, n_entries, parse_ierr)
            if (parse_ierr /= 0) then
                exitcode = 1
                if (use_json) then
                    write (output_unit, '(a)') '{"tests":[],"summary":'// &
                        '{"passed":0,"failed":0,"skipped":0,'// &
                        '"total_seconds":0},"exit_code":1,'// &
                        '"error":"could not parse test results"}'
                else
                    write (error_unit, '(a)') 'fo: could not parse test results'
                end if
                call process_exit(1)
                return
            end if
            if (present(junit_path)) then
                if (len(junit_path) > 0) call write_junit(junit_path, test_log)
            end if
            if (use_json .and. present(model)) then
                allocate (absent(0))
                if (present(listed) .and. present(expected)) then
                    do i = 1, merge(size(expected), 0, listed)
                        do c = 1, n_entries
                            if (trim(entries(c)%name) == &
                                model%cases(expected(i))%name) exit
                        end do
                        if (c > n_entries) absent = [absent, expected(i)]
                    end do
                end if
                if (present(changed)) then
                    allocate (with_changed(n_entries + size(absent) + size(changed)))
                    with_changed(1:n_entries) = entries(1:n_entries)
                    do i = 1, size(absent)
                        ! Its build failed or the run ended before the case.
                        n_entries = n_entries + 1
                        with_changed(n_entries)%name = model%cases(absent(i))%name
                        with_changed(n_entries)%status = 'UNTESTED'
                        with_changed(n_entries)%reason = &
                            'no result: the build or the run failed before this case'
                        with_changed(n_entries)%seconds = 0.0
                        with_changed(n_entries)%exit_code = 0
                    end do
                    do i = 1, size(changed)
                        n_entries = n_entries + 1
                        with_changed(n_entries)%name = model%cases(changed(i))%name
                        with_changed(n_entries)%status = 'CHANGED'
                        with_changed(n_entries)%reason = &
                            'inputs changed since the case list was written'
                        with_changed(n_entries)%seconds = 0.0
                        with_changed(n_entries)%exit_code = 0
                    end do
                    call move_alloc(with_changed, entries)
                end if
                if (present(digests)) then
                    if (allocated(digests)) then
                        do i = 1, n_entries
                            c = model_find_case(model, trim(entries(i)%name))
                            if (c > 0) entries(i)%digest = digests(c)
                        end do
                    end if
                end if
            end if

            if (present(require_results)) then
                if (require_results .and. n_entries == 0 .and. exitcode == 0) then
                    if (use_json) then
                        write (output_unit, '(a)') '{"tests":[],"exit_code":1,'// &
                            '"error":"selected tests produced no results"}'
                    else
                        write (error_unit, '(a)') 'fo: selected tests produced no results'
                    end if
                    call process_exit(1)
                end if
            end if

            ! `fo test` normally prints an aggregate count and the failures, and the
            ! per-test log is deleted. A CI that diffs the fail-name set against a
            ! baseline needs every name reported, pass included; FO_TEST_REPORT_NAMES=1
            ! prints the TEST_RESULT lines to stdout before the log goes away.
            if (env_flag('FO_TEST_REPORT_NAMES')) then
                do i = 1, n_entries
                    write (secs_out, '(F8.2)') entries(i)%seconds
                    write (exit_out, '(i0)') entries(i)%exit_code
                    write (output_unit, '(a,a,a,a,a,a,a,a)') 'TEST_RESULT ', &
                        trim(entries(i)%name), ' ', trim(entries(i)%status), ' ', &
                        trim(exit_out), ' ', trim(secs_out)
                end do
            end if

            if (use_json) then
                compact = .true.
                if (present(json_full)) compact = .not. json_full
                call format_test_results_json(entries, n_entries, exitcode, &
                    json_output, test_log, compact, project_dir)
                if (present(targets_json)) then
                    if (len(targets_json) > 0) json_output = &
                        json_output(1:len(json_output) - 1)//',"targets":'// &
                        targets_json//'}'
                end if
                write (output_unit, '(a)') json_output
            else if (n_entries > 0) then
                bounded = .true.
                if (present(full_text)) bounded = .not. full_text
                call format_test_results_text(entries, n_entries, test_log, &
                    summary_mode, human_output, bounded, project_dir)
                if (len_trim(human_output) > 0) then
                    write (output_unit, '(a)') human_output
                end if
            else if (exitcode == 0) then
                if (.not. summary_mode) return
                write (output_unit, '(a)') '0 pass (0.00s summed)'
                return
            else
                call diagnostic_from_log('test', test_log, 'fo test', diag)
                if (trim(diag%kind) == 'build') then
                    write (error_unit, '(a,a)') 'fo: build failed: ', trim(diag%message)
                    if (len_trim(diag%target) > 0) write (error_unit, '(a,a)') &
                        'fo: failed step: ', trim(diag%target)
                    if (len_trim(diag%file) > 0) then
                        write (error_unit, '(a,a,a,i0)') 'fo: at: ', &
                            trim(diag%file), ':', diag%line
                    end if
                else
                    write (error_unit, '(a,a)') 'fo: test failed: ', trim(diag%message)
                    call collect_failed_test_names(test_log, failed_tests, n_failed_tests)
                    if (n_failed_tests > 1) call report_failed_tests(failed_tests, &
                        n_failed_tests)
                    if (len_trim(diag%target) > 0) then
                        write (error_unit, '(a,a)') 'fo: target: ', trim(diag%target)
                    end if
                end if
                if (len_trim(diag%hint) > 0) then
                    write (error_unit, '(a,a)') 'fo: hint: ', trim(diag%hint)
                end if
                if (len_trim(diag%rerun) > 0) then
                    write (error_unit, '(a,a)') 'fo: rerun: ', trim(diag%rerun)
                end if
                write (error_unit, '(a,a)') 'fo: log: ', trim(test_log)
            end if

            if (exitcode /= 0) then
                ! The JSON report holds what it needs of the log.
                if (use_json) call delete_tmpfile(test_log)
                call process_exit(1)
            end if
        end subroutine report_test_result

        subroutine cmd_graph()
            character(len=:), allocatable :: text, err_text
            integer :: exitcode

            if (has_arg('--layers')) then
                call graph_layers()
                return
            end if
            call command_graph('.', has_arg('--dot'), text, err_text, exitcode)
            call emit_command(text, err_text, exitcode)
        end subroutine cmd_graph

        subroutine graph_layers()
            !! `fo graph --layers [--json]`: layering check on the project model.
            !! Exit 0 clean, 1 on a violation, 2 when no model can be loaded.
            use fo_build_backend, only: backend_profile, profile_flags
            use fo_project_model, only: project_model_t, model_layering_t
            use fo_project_load, only: project_has_model, project_layering, &
                project_layering_text, project_layering_json
            type(backend_t) :: b
            type(project_model_t) :: model
            type(model_layering_t) :: report
            type(string_t), allocatable :: unscanned(:)
            character(len=:), allocatable :: message, text
            integer :: ierr

            b = detect_backend(fs_canonical_path('.'))
            if (b%kind == BACKEND_NONE) then
                write (error_unit, '(a)') 'fo: no fpm.toml or CMakeLists.txt found'
                call process_exit(2)
            end if
            if (.not. project_has_model(b)) then
                write (error_unit, '(a)') &
                    'fo graph --layers: no project model with FO_CMAKE_NATIVE'
                call process_exit(2)
            end if
            call backend_profile(b, '')
            call project_layering(b, trim(profile_flags('')), model, report, &
                unscanned, ierr, message)
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo graph --layers: '//message
                call process_exit(2)
            end if
            if (has_arg('--json')) then
                call project_layering_json(trim(b%project_dir), model, report, &
                    unscanned, text)
            else
                call project_layering_text(trim(b%project_dir), model, report, &
                    unscanned, text)
                text = text(1:len(text) - 1)
            end if
            write (output_unit, '(a)') text
            if (size(report%violations) > 0) call process_exit(1)
        end subroutine graph_layers

        subroutine cmd_lint()
            use fo_lint_deep, only: lint_deep_print
            use fo_process, only: process_getcwd
            use fo_fs, only: fs_realpath
            use fx_path, only: path_normalize, path_is_absolute
            character(len=512), allocatable :: selected(:)
            integer :: i, n_selected, arg_length, status
            character(len=512) :: argument
            character(len=4096) :: resolved, cwd
            character(len=:), allocatable :: text, deep_report, tail, err_text, normalized
            integer :: exitcode
            logical :: ok, deep, fix, json_mode, safety, roots, inventory
            character(len=:), allocatable :: possible

            if (has_arg('--guard')) then
                call run_guard()
                return
            end if
            deep = has_arg('--deep')
            fix = has_arg('--fix')
            safety = .not. has_arg('--no-safety')
            if (has_arg('--strict') .and. .not. safety) then
                write (error_unit, '(a)') 'fo lint: --strict cannot combine with --no-safety'
                call process_exit(2)
            end if
            roots = has_arg('--library-roots')
            inventory = has_arg('--unsafe-inventory')
            possible = ''
            if (has_arg('--all')) possible = 'all'
            json_mode = has_arg('--json') .or. has_arg('--json=compact') .or. &
                has_arg('--json=full')
            allocate (selected(max(0, nargs - 1)))
            call process_getcwd(cwd, status)
            if (status /= 0) then
                write (error_unit, '(a)') 'fo lint: cannot identify working directory'
                call process_exit(2)
            end if
            n_selected = 0
            do i = 2, nargs
                call get_command_argument(i, length=arg_length)
                if (arg_length > len(argument)) then
                    write (error_unit, '(a)') &
                        'fo lint: source argument exceeds 512 characters'
                    call process_exit(2)
                end if
                call get_command_argument(i, argument)
                select case (trim(argument))
                case ('--deep', '--fix', '--json', '--json=compact', '--json=full', &
                      '--no-safety', '--library-roots', '--unsafe-inventory', '--all', &
                      '--strict')
                    cycle
                case default
                    if (index(argument, '--possible=') == 1) then
                        if (possible /= 'all') possible = possible//','// &
                            trim(argument(len('--possible=') + 1:))
                        cycle
                    end if
                    if (len_trim(argument) == 0) then
                        write (error_unit, '(a)') 'fo lint: empty source argument'
                        call process_exit(2)
                    end if
                    if (argument(1:1) == '-') then
                        write (error_unit, '(a)') 'fo lint: unknown option '//trim(argument)
                        call process_exit(2)
                    end if
                    n_selected = n_selected + 1
                    if (path_is_absolute(trim(argument))) then
                        normalized = path_normalize(trim(argument))
                    else
                        normalized = path_normalize(trim(cwd)//'/'//trim(argument))
                    end if
                    call fs_realpath(normalized, resolved, ok)
                    if (ok) normalized = trim(resolved)
                    if (len(normalized) > len(argument)) then
                        write (error_unit, '(a)') &
                            'fo lint: normalized source path exceeds 512 characters'
                        call process_exit(2)
                    end if
                    selected(n_selected) = normalized
                end select
            end do

            if (fix .and. (deep .or. n_selected > 0)) then
                write (error_unit, '(a)') &
                    'fo lint: --fix cannot combine with --deep or selected sources'
                call process_exit(2)
            end if
            call command_lint('.', selected(:n_selected), deep, fix, json_mode, text, &
                deep_report, tail, err_text, exitcode, safety, roots, inventory, possible, &
                has_arg('--strict'))
            if (len(text) > 0) write (output_unit, '(a)', advance='no') text
            if (len(deep_report) > 0) call lint_deep_print(deep_report)
            call emit_command(tail, err_text, exitcode)
        end subroutine cmd_lint

        subroutine run_guard()
            use fo_lint_guard, only: contract_guard
            character(len=512) :: argument, base
            character(len=:), allocatable :: text
            integer :: i, exitcode

            base = 'origin/main'
            do i = 2, nargs
                call get_command_argument(i, argument)
                if (trim(argument) /= '--guard') cycle
                if (i < nargs) then
                    call get_command_argument(i + 1, argument)
                    if (argument(1:1) /= '-') base = argument
                end if
            end do
            call contract_guard('.', trim(base), text, exitcode)
            write (output_unit, '(a)', advance='no') text
            call process_exit(exitcode)
        end subroutine run_guard

        subroutine cmd_fmt()
            integer :: exitcode, selection
            integer :: i, n_fmt_files
            character(len=MAX_PATH) :: arg
            character(len=MAX_PATH), allocatable :: fmt_files(:)
            character(len=8192) :: fmt_output
            character(len=16) :: suffix, deep_flag
            logical :: check_mode, changed_mode, deep_mode

            if (has_arg('--help') .or. has_arg('-h')) then
                write (output_unit, '(a)') 'usage: fo fmt [--check] [--changed] [--deep] [path ...]'
                write (output_unit, '(a)') ''
                write (output_unit, '(a)') 'Formats project Fortran sources.'
                write (output_unit, '(a)') 'With paths, formats only the listed Fortran sources.'
                write (output_unit, '(a)') 'With --changed, formats Git-dirty Fortran sources only.'
                write (output_unit, '(a)') 'With --check, checks formatting without modifying files.'
                write (output_unit, '(a)') 'With --deep, uses fluff AST formatter (requires fluff on PATH).'
                write (output_unit, '(a)') 'Reads compatible .fprettify settings with fo native formatting.'
                write (output_unit, '(a)') 'Falls back to fo native formatting when no fprettify config exists.'
                return
            end if

            check_mode = has_arg('--check')
            changed_mode = has_arg('--changed')
            deep_mode = has_arg('--deep')
            n_fmt_files = 0
            call reserve(fmt_files, command_argument_count())
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                select case (trim(arg))
                case ('--check', '--changed', '--deep')
                    cycle
                case default
                    if (len_trim(arg) > 0) then
                        if (arg(1:1) == '-') then
                            write (error_unit, '(a)') 'fo fmt: unknown option: '//trim(arg)
                            call process_exit(1)
                        end if
                    end if
                    n_fmt_files = n_fmt_files + 1
                    fmt_files(n_fmt_files) = arg
                end select
            end do

            if (changed_mode) then
                if (check_mode) then
                    write (error_unit, '(a)') 'fo fmt: --check and --changed cannot be combined'
                    call process_exit(1)
                end if
                if (n_fmt_files > 0) then
                    write (error_unit, '(a)') 'fo fmt: --changed does not accept paths'
                    call process_exit(1)
                end if
            end if

            if (changed_mode) then
                selection = FMT_SELECT_CHANGED
            else if (n_fmt_files > 0) then
                selection = FMT_SELECT_FILES
            else
                selection = FMT_SELECT_ALL
            end if
            call fmt_sources('.', selection, check_mode, deep_mode, fmt_files, n_fmt_files, &
                fmt_output, exitcode)

            if (check_mode) then
                if (len_trim(fmt_output) > 0) &
                    write (error_unit, '(a)') trim(fmt_output)
                if (exitcode /= 0) call process_exit(1)
                return
            end if

            suffix = ''
            deep_flag = ''
            if (deep_mode) then
                suffix = ' (deep)'
                deep_flag = ' --deep'
            end if
            if (exitcode /= 0) then
                if (len_trim(fmt_output) > 0) then
                    write (error_unit, '(a)') trim(fmt_output)
                else if (changed_mode) then
                    write (error_unit, '(a)') 'fo fmt'//trim(deep_flag)// &
                        ' --changed: no Git worktree'
                else
                    write (error_unit, '(a)') 'fo fmt'//trim(deep_flag)// &
                        ': formatting failed'
                end if
                call process_exit(1)
            end if
            select case (selection)
            case (FMT_SELECT_CHANGED)
                write (output_unit, '(a)') 'formatted changed sources'//trim(suffix)
            case (FMT_SELECT_FILES)
                write (output_unit, '(a)') 'formatted selected sources'//trim(suffix)
            case default
                write (output_unit, '(a)') 'formatted'//trim(suffix)
            end select
        end subroutine cmd_fmt

        subroutine cmd_install()
            character(len=256) :: prefix
            character(len=512) :: error_message
            character(len=:), allocatable :: text, err_text
            integer :: exitcode, status

            call parse_install_args(prefix, error_message, status)
            if (status /= 0) then
                write (error_unit, '(a,a)') 'fo install: ', trim(error_message)
                write (error_unit, '(a)') 'fo install: use --help for usage'
                call process_exit(2)
            end if

            call command_install('.', trim(prefix), text, err_text, exitcode)
            call emit_command(text, err_text, exitcode)
        end subroutine cmd_install

        subroutine parse_install_args(prefix, error_message, exitcode)
            character(len=*), intent(out) :: prefix, error_message
            integer, intent(out) :: exitcode
            character(len=256) :: arg, value
            character(len=512) :: home
            integer :: i, status, equals_at

            call get_environment_variable('HOME', home, status=status)
            if (status /= 0 .or. len_trim(home) == 0) home = '/usr/local'
            prefix = trim(home)//'/.local'
            error_message = ''
            exitcode = 0

            i = 2
            do while (i <= command_argument_count())
                call get_command_argument(i, arg)
                if (trim(arg) == '--prefix') then
                    if (i == command_argument_count()) then
                        error_message = 'missing value for --prefix'
                        exitcode = 2
                        return
                    end if
                    call get_command_argument(i + 1, prefix)
                    if (len_trim(prefix) == 0) then
                        error_message = 'prefix must not be empty'
                        exitcode = 2
                        return
                    end if
                    if (prefix(1:1) == '-') then
                        error_message = 'invalid value for --prefix: '//trim(prefix)
                        exitcode = 2
                        return
                    end if
                    i = i + 2
                    cycle
                else if (index(trim(arg), '--prefix=') == 1) then
                    equals_at = index(trim(arg), '=')
                    value = arg(equals_at + 1:)
                    if (len_trim(value) == 0) then
                        error_message = 'prefix must not be empty'
                        exitcode = 2
                        return
                    end if
                    if (value(1:1) == '-') then
                        error_message = 'invalid value for --prefix: '//trim(value)
                        exitcode = 2
                        return
                    end if
                    prefix = value
                    i = i + 1
                else
                    error_message = 'unknown option: '//trim(arg)
                    exitcode = 2
                    return
                end if
            end do
        end subroutine parse_install_args

        subroutine cmd_clean()
            use fo_clean_stale, only: clean_stale_run, CLEAN_STALE_DEFAULT_KEEP
            type(backend_t) :: b
            character(len=512) :: arg
            integer :: i, n_removed, exitcode, keep
            integer(8) :: freed_bytes
            logical :: purge_store, stale_only, stale_blocked, gremlin_only
            character(len=:), allocatable :: text
            logical :: want_help

            ! `--help` must never reach the destructive path below. The flag loop
            ! only knows --cache/--all/--stale/--keep and ignores everything else, so
            ! `fo clean --help` used to fall through and wipe the build tree while
            ! printing no usage at all (#136). The flag a cautious user types to ask
            ! what a command does is exactly the one that must not act.
            want_help = .false.
            do i = 1, command_argument_count()
                call get_command_argument(i, arg)
                if (trim(arg) == '--help' .or. trim(arg) == '-h') want_help = .true.
            end do
            if (want_help) then
                write (output_unit, '(a)') 'usage: fo clean [OPTIONS]'
                write (output_unit, '(a)') ''
                write (output_unit, '(a)') &
                    '  (no flags)   drop this project''s build/ tree; the shared'// &
                    ' cache is kept'
                write (output_unit, '(a)') &
                    '  --stale      drop only unreferenced artifacts, keeping the'// &
                    ' newest N archives'
                write (output_unit, '(a)') &
                    '  --keep N     number of unreferenced archives to keep with'// &
                    ' --stale'
                write (output_unit, '(a)') &
                    '  --cache      also purge the shared content-addressed store'// &
                    ' (cold-starts every project)'
                write (output_unit, '(a)') &
                    '  --gremlin    evict old inactive views under the Gremlin budget'
                write (output_unit, '(a)') &
                    '  --all        same as --cache'
                write (output_unit, '(a)') &
                    '  -h, --help   print this text and exit without deleting'// &
                    ' anything'
                return
            end if

            ! Default clean is project-scoped: drop only this project's build/ tree
            ! (a disposable view that fo regenerates). The content-addressed cache
            ! is shared across projects; purging it forces cold builds elsewhere.
            ! Purge it only when explicitly asked.
            purge_store = .false.
            stale_only = .false.
            gremlin_only = .false.
            keep = CLEAN_STALE_DEFAULT_KEEP
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                if (trim(arg) == '--cache' .or. trim(arg) == '--all') &
                    purge_store = .true.
                if (trim(arg) == '--stale') stale_only = .true.
                if (trim(arg) == '--gremlin') gremlin_only = .true.
                if (trim(arg) == '--keep') then
                    call get_command_argument(i + 1, arg)
                    read (arg, *, iostat=n_removed) keep
                    if (n_removed /= 0) keep = CLEAN_STALE_DEFAULT_KEEP
                end if
            end do

            ! `--stale` is the opposite trade from a full clean: keep everything the
            ! last build still references, delete the generations a content-addressed
            ! tree can never revisit. ffc carried 6.5 GB of unreachable link archives
            ! and stale compiler profile dirs this way.
            if (gremlin_only) then
                call clean_gremlin()
                return
            end if
            if (stale_only) then
                b = detect_backend(fs_canonical_path('.'))
                call clean_stale_run(trim(b%project_dir), keep, n_removed, &
                    freed_bytes, verbose=.true., blocked=stale_blocked)
                if (stale_blocked) then
                    write (error_unit, '(a)') 'fo clean --stale: a build holds the '// &
                        'project lock; nothing removed'
                    return
                end if
                write (output_unit, '(a,i0,a,f0.1,a,i0,a)') &
                    'stale artifacts removed: ', n_removed, ' entries, ', &
                    real(freed_bytes)/1024.0/1024.0, ' MiB (kept the newest ', keep, &
                    ' unreferenced archives)'
                return
            end if

            call command_clean('.', purge_store, text, exitcode)
            call emit_command(text, '', exitcode)
        end subroutine cmd_clean

        subroutine clean_gremlin()
            use fo_gremlin_retention, only: gremlin_trim_cache
            use fo_gremlin_context, only: common_generation_cas_root
            use fo_gremlin_generation_lease, only: gremlin_generation_prune_inactive
            character(len=4096) :: root, message
            character(len=*), parameter :: ANCHOR = '/gremlin/generations-v2/'// &
                '0000000000000000000000000000000000000000000000000000000000000000'
            integer :: ierr, removed, pruned, generations, round

            generations = 0
            call common_generation_cas_root(root, ierr, message)
            ! Candidates come in batches; stop when a batch frees nothing.
            do round = 1, 100000
                if (ierr /= 0) exit
                call gremlin_generation_prune_inactive(trim(root)//ANCHOR, ierr, &
                    message, pruned=pruned)
                generations = generations + pruned
                if (pruned == 0) exit
            end do
            if (ierr /= 0) then
                write (error_unit, '(a)') 'fo clean --gremlin: '//trim(message)
                call process_exit(1)
            end if
            write (output_unit, '(a,i0)') 'inactive Gremlin generations removed: ', &
                generations
            if (ierr == 0) then
                ! The trim service derives the common state root from a lane path.
                removed = gremlin_trim_cache('', trim(root)// &
                    '/gremlin/projects/_/_', period=0)
                if (removed < 0) ierr = -removed
            end if
            if (ierr /= 0) then
                write (error_unit, '(a,i0)') 'fo clean --gremlin: eviction error ', ierr
                call process_exit(1)
            end if
            write (output_unit, '(a,i0)') 'inactive Gremlin views removed: ', removed
        end subroutine clean_gremlin

        subroutine cmd_update()
            use fo_dep_update, only: dep_update_run
            type(backend_t) :: b
            character(len=1024) :: update_error
            integer :: n_deps
            logical :: refreshed

            b = detect_backend(fs_canonical_path('.'))
            call dep_update_run(trim(b%project_dir), n_deps, refreshed, update_error)
            if (len_trim(update_error) > 0) then
                write (error_unit, '(a)') 'fo update: '//trim(update_error)
                call process_exit(1)
            end if
            if (.not. refreshed) then
                write (output_unit, '(a)') &
                    'no git or registry dependencies to refresh'
                return
            end if
            write (output_unit, '(a,i0,a)') 'dropped cached sources and objects for ', &
                n_deps, ' external dependency(ies); the next build re-fetches them'
        end subroutine cmd_update

        function first_option() result(option)
            character(len=:), allocatable :: option
            character(len=16) :: arg

            arg = ''
            if (command_argument_count() > 1) call get_command_argument(2, arg)
            option = trim(arg)
        end function first_option

        subroutine cmd_pins(users)
            use fo_pins, only: pins_command, users_command
            use fortstd_string, only: string_list_t
            use fortstd_program, only: program_arguments
            logical, intent(in) :: users
            type(string_list_t) :: all, rest
            integer :: i
            logical :: failed

            call program_arguments(all)
            do i = 3, all%n
                call rest%push(all%items(i)%s)
            end do
            if (users) then
                call users_command(rest, failed)
            else
                call pins_command(rest, failed)
            end if
            if (failed) call process_exit(1)
        end subroutine cmd_pins

        subroutine cmd_info()
            character(len=:), allocatable :: text
            integer :: exitcode

            call command_info('.', has_arg('--capabilities'), text, exitcode)
            call emit_command(text, '', exitcode)
        end subroutine cmd_info

        subroutine emit_command(text, err_text, exitcode)
            !! Print a command's stdout and stderr texts and apply its exit code.
            character(len=*), intent(in) :: text, err_text
            integer, intent(in) :: exitcode

            if (len(text) > 0) write (output_unit, '(a)', advance='no') text
            if (len(err_text) > 0) write (error_unit, '(a)', advance='no') err_text
            if (exitcode /= 0) call process_exit(exitcode)
        end subroutine emit_command

        subroutine cmd_watch()
            use fo_watch, only: watch_loop
            character(len=256) :: arg
            logical :: fmt_mode
            integer :: i

            fmt_mode = .false.
            do i = 2, command_argument_count()
                call get_command_argument(i, arg)
                if (trim(arg) == '--fmt') fmt_mode = .true.
            end do
            call watch_loop('.', fmt_mode=fmt_mode)
        end subroutine cmd_watch

        subroutine cmd_mcp_server()
            use fo_mcp, only: mcp_serve
            call mcp_serve()
        end subroutine cmd_mcp_server

        subroutine cmd_lsp()
            use fo_lsp, only: lsp_serve
            call lsp_serve()
        end subroutine cmd_lsp

        subroutine cmd_new()
            character(len=256) :: target, proj
            logical :: is_library
            integer :: nargs, i, ierr, pos
            character(len=256) :: arg

            nargs = command_argument_count()
            if (nargs < 2) then
                write (error_unit, '(a)') 'usage: fo new [--lib] <name>'
                stop 1
            end if

            is_library = .false.
            target = ''
            do i = 2, nargs
                call get_command_argument(i, arg)
                if (trim(arg) == '--lib') then
                    is_library = .true.
                else if (len_trim(target) == 0) then
                    target = arg
                end if
            end do

            if (len_trim(target) == 0) then
                write (error_unit, '(a)') 'fo: project name required'
                stop 1
            end if

            proj = target
            pos = index(trim(target), '/', back=.true.)
            if (pos > 0) proj = target(pos + 1:)

            call scaffold_project(trim(target), trim(proj), is_library, ierr)
            if (ierr /= 0) stop 1
        end subroutine cmd_new

        subroutine cmd_init()
            character(len=256) :: cwd, name
            integer :: ierr, status, pos

            call get_environment_variable('PWD', cwd, status=status)
            if (status /= 0 .or. len_trim(cwd) == 0) then
                cwd = '.'
            end if

            name = cwd
            pos = index(trim(cwd), '/', back=.true.)
            if (pos > 0) then
                name = cwd(pos + 1:)
            end if

            call scaffold_project('.', trim(name), .false., ierr)
            if (ierr /= 0) stop 1
        end subroutine cmd_init

    end subroutine cli_entry

end module fo_cli_entry
