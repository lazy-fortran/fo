module fo_commands
    !! One routine per command shared by the CLI and the MCP server. Each
    !! returns its stdout text, its stderr text and an exit code; the CLI
    !! prints them and the MCP server wraps them. Nothing here writes to a
    !! stream, and every text is a deferred-length string, so output is never
    !! truncated by a buffer.
    use fo_scan, only: scan_unit_t, scan_dir, MAX_PATH
    use fx_dag, only: dag_t, dag_to_dot
    use fo_dag_bridge, only: build_dag_from_units
    use fo_build_backend, only: backend_t, detect_backend, backend_clean, &
        BACKEND_NONE, BACKEND_NATIVE, BACKEND_CMAKE
    use fo_cache, only: cache_schema, cache_store_root
    use fo_capabilities, only: capabilities_t, detect_capabilities, &
        capabilities_text, capabilities_json
    use fo_check, only: check_result_t, fo_check_run, fo_changed_modules, &
        should_report_language
    use fo_check_output, only: check_result_compact_json, check_result_full_json
    use fo_language, only: language_check, message_t, message_text
    use fo_unused_imports, only: fix_unused_imports, is_import
    use fo_install, only: install_native_executables
    use fo_lint, only: lint_warning_t, lint_compiler, &
        lint_dedup_warnings, project_sources, lint_all_json, &
        collect_dependency_sources
    use fo_lint_deep, only: lint_deep_run
    use fo_progress, only: progress_suppress
    use fo_project_load, only: project_has_model, project_affected
    use fo_project_model, only: model_request_t, model_selection_t, project_model_t, &
        SELECT_OK
    use fo_source_files, only: source_files
    use fo_util, only: strip_path_prefix_in_str
    use fx_path, only: path_normalize, path_is_absolute
    use fortstd_json_build, only: json_array_end, json_array_start, json_builder_t, &
        json_key_int, json_key_string, json_object_end, json_object_start, json_to_string
    use fortstd_string, only: string_list_t, string_t, builder_t
    implicit none
    private
    public :: command_graph, command_info, command_changed, command_clean
    public :: command_install, command_check, command_lint, failed_tests_text

    character(len=1), parameter :: LF = achar(10)

contains

    subroutine add_line(b, line)
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: line

        call b%add(line)
        call b%add(LF)
    end subroutine add_line

    subroutine add_count(b, label, n, suffix)
        type(builder_t), intent(inout) :: b
        character(len=*), intent(in) :: label, suffix
        integer, intent(in) :: n
        character(len=16) :: digits

        write (digits, '(i0)') n
        call add_line(b, label//trim(digits)//suffix)
    end subroutine add_count

    function scan_root_of(dir, b) result(root)
        character(len=*), intent(in) :: dir
        type(backend_t), intent(in) :: b
        character(len=:), allocatable :: root

        root = trim(dir)
        if (b%kind /= BACKEND_NONE) root = trim(b%project_dir)
    end function scan_root_of

    subroutine strip_dir(text, dir)
        !! Report paths relative to the project directory, as the CLI does
        !! when it runs inside it.
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), intent(in) :: dir

        if (trim(dir) == '.' .or. len_trim(dir) == 0) return
        call strip_path_prefix_in_str(text, trim(dir)//'/')
    end subroutine strip_dir

    subroutine command_graph(dir, dot, text, err_text, exitcode)
        character(len=*), intent(in) :: dir
        logical, intent(in) :: dot
        character(len=:), allocatable, intent(out) :: text, err_text
        integer, intent(out) :: exitcode

        type(backend_t) :: b
        type(scan_unit_t), allocatable :: units(:)
        type(dag_t) :: dag
        type(builder_t) :: out
        character(len=:), allocatable :: dot_out
        integer :: n_units, ierr, i, j

        err_text = ''
        b = detect_backend(trim(dir))
        call scan_dir(scan_root_of(dir, b), units, n_units, ierr)
        if (ierr /= 0) then
            text = ''
            err_text = 'fo: scan failed'//LF
            exitcode = 1
            return
        end if
        call build_dag_from_units(units, n_units, dag)
        exitcode = 0
        if (dot) then
            call dag_to_dot(dag, dot_out)
            text = trim(dot_out)//LF
            return
        end if
        call out%clear()
        do i = 1, dag%n_nodes
            if (dag%nodes(i)%n_edges == 0) then
                call add_line(out, trim(dag%nodes(i)%label))
            else
                do j = 1, dag%nodes(i)%n_edges
                    call add_line(out, trim(dag%nodes(i)%label)//' -> '// &
                        trim(dag%nodes(dag%nodes(i)%edges(j))%label))
                end do
            end if
        end do
        text = out%str()
    end subroutine command_graph

    subroutine command_info(dir, capabilities, text, exitcode)
        character(len=*), intent(in) :: dir
        logical, intent(in) :: capabilities
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: exitcode

        type(backend_t) :: b
        type(scan_unit_t), allocatable :: units(:)
        type(dag_t) :: dag
        type(builder_t) :: out
        type(capabilities_t) :: cap
        character(len=2048) :: cap_text
        character(len=512) :: cache_text
        integer :: n_units, ierr

        exitcode = 0
        if (capabilities) then
            call detect_capabilities(cap)
            call capabilities_text(cap, cap_text)
            text = trim(cap_text)//LF
            return
        end if
        b = detect_backend(trim(dir))
        call out%clear()
        select case (b%kind)
        case (BACKEND_NATIVE)
            call add_line(out, 'backend: native')
        case (BACKEND_CMAKE)
            call add_line(out, 'backend: cmake')
        case default
            call add_line(out, 'backend: none')
        end select
        call cache_schema(cache_text)
        call add_line(out, 'cache-schema: '//trim(cache_text))
        call cache_store_root(cache_text)
        call add_line(out, 'cache-root: '//trim(cache_text))
        call add_line(out, 'cache-shards: 256')
        call scan_dir(scan_root_of(dir, b), units, n_units, ierr)
        if (ierr == 0) then
            call build_dag_from_units(units, n_units, dag)
            call add_count(out, 'files: ', n_units, '')
            call add_count(out, 'modules: ', dag%n_nodes, '')
        end if
        text = out%str()
    end subroutine command_info

    subroutine command_changed(dir, text, err_text, exitcode)
        character(len=*), intent(in) :: dir
        character(len=:), allocatable, intent(out) :: text, err_text
        integer, intent(out) :: exitcode

        type(dag_t) :: dag
        integer, allocatable :: changed_ids(:), affected_ids(:)
        integer :: n_changed, n_affected
        integer :: n_cached, ierr, i
        character(len=MAX_PATH), allocatable :: filenames(:)
        type(backend_t) :: b
        type(model_request_t) :: request
        type(model_selection_t) :: selection
        type(project_model_t) :: model
        type(string_t), allocatable :: changed(:), widen_reasons(:)
        type(builder_t) :: out
        character(len=:), allocatable :: message

        err_text = ''
        call fo_changed_modules(trim(dir), dag, changed_ids, n_changed, &
            affected_ids, n_affected, n_cached, ierr, filenames=filenames)
        if (ierr /= 0) then
            text = ''
            err_text = 'fo: scan or dag failed'//LF
            exitcode = 1
            return
        end if
        exitcode = 0
        call out%clear()
        if (n_changed == 0) then
            call add_count(out, 'all ', n_cached, ' modules cached')
            text = out%str()
            return
        end if
        call add_count(out, 'changed (', n_changed, '):')
        do i = 1, n_changed
            call add_line(out, '  '//trim(dag%nodes(changed_ids(i))%label)//'  '// &
                trim(filenames(changed_ids(i))))
        end do
        call add_count(out, 'affected (', n_affected, '):')
        do i = 1, n_affected
            call add_line(out, '  '//trim(dag%nodes(affected_ids(i))%label)//'  '// &
                trim(filenames(affected_ids(i))))
        end do
        ! Affected tests come from the project model, as in fo test
        ! --only-changed and fo check.
        b = detect_backend(trim(dir))
        if (project_has_model(b)) then
            allocate (changed(n_changed))
            do i = 1, n_changed
                changed(i)%s = trim(filenames(changed_ids(i)))
            end do
            allocate (request%names(0), request%include_labels(0), &
                request%exclude_labels(0), request%layers(0))
            call project_affected(b, '', request, changed, model, selection, &
                widen_reasons, ierr, message)
            if (ierr /= 0) then
                call add_line(out, 'affected tests unavailable: '//message)
            else if (selection%status /= SELECT_OK) then
                call add_line(out, 'affected tests (0):')
            else
                call add_count(out, 'affected tests (', size(selection%cases), '):')
                do i = 1, size(selection%cases)
                    call add_line(out, '  '//trim(model%cases(selection%cases(i))%name))
                end do
                do i = 1, size(widen_reasons)
                    call add_line(out, 'affected selection widened: '// &
                        widen_reasons(i)%s)
                end do
            end if
        end if
        text = out%str()
    end subroutine command_changed

    subroutine command_clean(dir, purge_store, text, exitcode)
        character(len=*), intent(in) :: dir
        logical, intent(in) :: purge_store
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: exitcode

        type(backend_t) :: b
        type(builder_t) :: out
        character(len=512) :: store_root
        logical :: build_removed, store_removed

        call cache_store_root(store_root)
        b = detect_backend(trim(dir))
        call backend_clean(trim(b%project_dir), purge_store, build_removed, &
            store_removed)
        call out%clear()
        if (build_removed) call add_line(out, 'build tree cleared: '// &
            trim(b%project_dir)//'/build')
        if (store_removed) then
            call add_line(out, 'cache cleared: '//trim(store_root))
        else
            call add_line(out, &
                'cache kept (shared store); use `fo clean --cache` to purge it')
        end if
        text = out%str()
        exitcode = 0
    end subroutine command_clean

    subroutine command_install(dir, prefix, text, err_text, exitcode)
        !! An empty prefix selects $HOME/.local.
        character(len=*), intent(in) :: dir, prefix
        character(len=:), allocatable, intent(out) :: text, err_text
        integer, intent(out) :: exitcode

        type(backend_t) :: b
        character(len=512) :: home
        character(len=2048) :: message
        character(len=:), allocatable :: target
        integer :: status

        text = ''
        err_text = ''
        target = trim(prefix)
        if (len_trim(prefix) == 0) then
            call get_environment_variable('HOME', home, status=status)
            if (status /= 0 .or. len_trim(home) == 0) home = '/usr/local'
            target = trim(home)//'/.local'
        end if
        b = detect_backend(trim(dir))
        if (b%kind == BACKEND_NONE) then
            err_text = 'fo: no fpm.toml or CMakeLists.txt found'//LF
            exitcode = 1
            return
        end if
        call install_native_executables(b, target, message, exitcode)
        if (exitcode /= 0) then
            err_text = trim(message)//LF
        else
            text = trim(message)//LF
        end if
    end subroutine command_install

    subroutine command_check(dir, mode, quiet, text, err_text, exitcode)
        !! mode 0 text summary, 1 compact JSON, 2 full JSON. After a failed
        !! build err_text has all mistakes of the project. `quiet` suppresses
        !! progress output on stdout (the MCP transport).
        character(len=*), intent(in) :: dir
        integer, intent(in) :: mode
        logical, intent(in) :: quiet
        character(len=:), allocatable, intent(out) :: text, err_text
        integer, intent(out) :: exitcode

        type(check_result_t) :: res
        type(capabilities_t) :: cap
        type(builder_t) :: out, err
        character(len=2048) :: cap_json
        character(len=16) :: digits
        character(len=96) :: elapsed
        logical :: ok
        integer :: i

        cap_json = ''
        if (mode == 2) then
            call detect_capabilities(cap)
            call capabilities_json(cap, cap_json)
        end if
        if (quiet) call progress_suppress(.true.)
        call fo_check_run(trim(dir), res)
        if (quiet) call progress_suppress(.false.)

        call err%clear()
        if (should_report_language(res)) call language_report(trim(dir), err)
        ok = res%build_ok .and. res%tests_ok
        exitcode = 0
        if (.not. ok) exitcode = 1

        select case (mode)
        case (1)
            text = check_result_compact_json(res)//LF
        case (2)
            text = check_result_full_json(res, cap_json)//LF
        case default
            call out%clear()
            if (ok) then
                call add_summary(out, res)
                if (res%n_in_cycle > 0) call add_line(err, 'Warning: '// &
                    trim(cycle_text(res)))
            else if (.not. res%build_ok) then
                call add_line(out, 'Build: FAIL '//trim(res%error_msg))
            else
                write (elapsed, '(i0,a,i0,a,i0,a)') res%n_cached, ' cached, ', &
                    res%n_changed, ' changed, ', res%n_affected, ' affected'
                call add_line(out, 'Build: OK ('//trim(elapsed)//') Tests: FAIL '// &
                    trim(res%error_msg))
                call err%add(failed_tests_text(res%failed_tests, &
                    res%n_failed_tests))
            end if
            text = out%str()
        end select
        err_text = err%str()
        call strip_dir(text, dir)
        call strip_dir(err_text, dir)
    end subroutine command_check

    function failed_tests_text(failed, n_failed) result(text)
        !! List every failing test, not just the first: a single reported
        !! failure hides the rest and pushes the user to run stale binaries.
        character(len=*), intent(in) :: failed(:)
        integer, intent(in) :: n_failed
        character(len=:), allocatable :: text
        character(len=16) :: digits
        integer :: i

        text = ''
        if (n_failed < 1) return
        write (digits, '(i0)') n_failed
        if (n_failed == 1) then
            text = 'fo: 1 test failed:'//LF
        else
            text = 'fo: '//trim(digits)//' tests failed:'//LF
        end if
        do i = 1, n_failed
            text = text//'  - '//trim(failed(i))//LF
        end do
        text = text//'fo: rerun one with: fo test <name>  '// &
            '(never run build/fo/bin/* directly; that can be stale)'//LF
    end function failed_tests_text

    subroutine add_summary(b, res)
        type(builder_t), intent(inout) :: b
        type(check_result_t), intent(in) :: res
        character(len=256) :: line
        character(:), allocatable :: tests

        if (res%n_tests_selected == 0) then
            tests = 'not run (0 affected; '
        else
            tests = 'pass ('
        end if
        write (line, '(a,i0,a,i0,a,i0,a,i0,a,a,f0.1,a)') &
            'Build: OK (', res%n_modules, ' modules, ', res%n_cached, ' cached, ', &
            res%n_changed, ' changed, ', res%n_affected, ' affected) Tests: ', &
            tests, res%elapsed, 's)'
        call add_line(b, trim(line))
        if (res%n_tests_selected == 0) call add_line(b, &
            'fo: run fo test for the default suite')
    end subroutine add_summary

    function cycle_text(res) result(line)
        type(check_result_t), intent(in) :: res
        character(len=128) :: line

        write (line, '(i0,a,i0,a)') res%n_in_cycle, ' of ', res%n_modules, &
            ' modules in possible cycle'
    end function cycle_text

    subroutine language_report(dir, err)
        !! After the compiler rejected the build: every mistake of the project.
        character(len=*), intent(in) :: dir
        type(builder_t), intent(inout) :: err
        type(string_list_t) :: files
        type(message_t), allocatable :: messages(:)
        character(len=:), allocatable :: reason
        logical :: is_complete
        integer :: i, ierr

        call source_files(dir, files, ierr)
        if (ierr /= 0) return
        call language_check(dir, files, messages, is_complete, reason)
        do i = 1, size(messages)
            call err%add(message_text(messages(i)))
        end do
    end subroutine language_report

    subroutine command_lint(dir, sources, deep, fix, json, text, deep_report, tail, &
            err_text, exitcode, safety, library_roots, inventory_report, possible, strict)
        !! `sources` are absolute normalized paths; none selects the project.
        !! Human output is text, then the deep diagnostics in `deep_report`
        !! (rendered by fo_lint_deep, which writes to stdout), then tail.
        !! safety (the default) adds the safe-profile checks: definite
        !! findings fail the run, possible ones are reported.
        use fo_lint_safety, only: safety_finding_t, unsafe_inventory_t, &
            lint_safety_run, safety_text, safety_json, safety_inventory_text
        character(len=*), intent(in) :: dir
        character(len=*), intent(in) :: sources(:)
        logical, intent(in) :: deep, fix, json
        logical, intent(in), optional :: safety, library_roots, inventory_report
        !! Possible findings shown besides the default ones: codes separated
        !! by commas, or 'all'.
        character(len=*), intent(in), optional :: possible
        !! Fails unless every site is proven safe or marked with a reason.
        logical, intent(in), optional :: strict
        character(len=:), allocatable, intent(out) :: text, deep_report, tail, err_text
        integer, intent(out) :: exitcode

        type(backend_t) :: b
        type(message_t), allocatable :: advice(:)
        type(lint_warning_t), allocatable :: warnings(:)
        character(len=512), allocatable :: files(:), selected(:), dep_files(:)
        logical, allocatable :: wanted(:)
        character(len=:), allocatable :: root, deep_json, deep_error, candidate
        character(len=512) :: scratch
        type(builder_t) :: out
        integer :: n_advice, n_imports, n_warnings, i, j, n_files, n_selected
        integer :: n_removed, n_remaining, deep_count, deep_status
        logical :: matched, run_safety, roots, show_inventory, is_strict, is_complete
        integer :: n_open, n_mistakes
        type(safety_finding_t), allocatable :: safety_findings(:)
        type(unsafe_inventory_t) :: inventory
        type(string_list_t) :: checked
        type(message_t), allocatable :: mistakes(:)
        character(len=:), allocatable :: safety_error, language_reason
        integer :: n_safety, n_safety_errors, n_dep, n_hidden

        text = ''
        deep_report = ''
        tail = ''
        err_text = ''
        exitcode = 0
        b = detect_backend(trim(dir))
        root = scan_root_of(dir, b)

        if (fix) then
            call fix_unused_imports(root, n_removed, n_remaining, language_reason)
            if (len(language_reason) > 0) then
                err_text = 'fo lint --fix: '//language_reason//LF
                exitcode = 1
                return
            end if
            if (json) then
                write (scratch, '(a,i0,a,i0,a)') '{"removed":', n_removed, &
                    ',"remaining":', n_remaining, '}'
                text = trim(scratch)//LF
            else
                write (scratch, '(i0,a)') n_removed, ' unused import(s) removed'
                text = trim(scratch)//LF
                if (n_remaining > 0) then
                    write (scratch, '(i0,a)') n_remaining, &
                        ' unused import(s) remaining (not auto-removable)'
                    text = text//trim(scratch)//LF
                end if
            end if
            if (n_remaining > 0) exitcode = 1
            return
        end if

        call project_sources(root, files, n_files)
        allocate (wanted(n_files))
        wanted = size(sources) == 0
        do i = 1, size(sources)
            matched = .false.
            do j = 1, n_files
                candidate = trim(files(j))
                if (.not. path_is_absolute(candidate)) &
                    candidate = trim(current_dir())//'/'//candidate
                candidate = path_normalize(candidate)
                if (candidate == trim(sources(i))) then
                    wanted(j) = .true.
                    matched = .true.
                else if (index(candidate, trim(sources(i))//'/') == 1) then
                    wanted(j) = .true.
                    matched = .true.
                end if
            end do
            if (.not. matched) then
                err_text = 'fo lint: no supported source matches '// &
                    trim(sources(i))//LF
                exitcode = 2
                return
            end if
        end do
        selected = pack(files(:n_files), wanted)
        n_selected = size(selected)
        call lint_compiler(root, warnings, n_warnings, selected)
        call lint_dedup_warnings(warnings, n_warnings)
        do i = 1, n_selected
            call checked%push(trim(selected(i)))
        end do
        call language_check(root, checked, mistakes, is_complete, language_reason, &
            advice)
        n_mistakes = size(mistakes)
        n_imports = count(is_import(advice))
        n_advice = size(advice)
        deep_count = 0
        deep_status = 0
        deep_json = '[]'
        deep_error = ''
        if (deep) call lint_deep_run(root, selected, n_selected, deep_json, &
            deep_count, deep_status, deep_error)
        run_safety = .true.
        if (present(safety)) run_safety = safety
        roots = .false.
        if (present(library_roots)) roots = library_roots
        show_inventory = .false.
        if (present(inventory_report)) show_inventory = inventory_report
        is_strict = .false.
        if (present(strict)) is_strict = strict
        n_open = 0
        n_safety = 0
        n_hidden = 0
        n_safety_errors = 0
        allocate (safety_findings(0))
        safety_error = ''
        if (run_safety .or. show_inventory) then
            ! Summaries of the modules the project uses from its dependencies.
            call collect_dependency_sources(root, dep_files, n_dep)
            call lint_safety_run([files(:n_files), dep_files(:n_dep)], n_files + n_dep, &
                [wanted, spread(.false., 1, n_dep)], roots, safety_findings, n_safety, &
                inventory, safety_error, &
                dependency=[spread(.false., 1, n_files), spread(.true., 1, n_dep)])
            call drop_known(mistakes, safety_findings, n_safety)
            do i = 1, n_safety
                if (safety_findings(i)%definite) n_safety_errors = n_safety_errors + 1
                safety_findings(i)%file = repo_relative(safety_findings(i)%file, root)
            end do
            ! Possible findings of codes whose sampled precision is below 90 %
            ! are reported only on request.
            j = 0
            do i = 1, n_safety
                if (is_strict .or. .not. gated(safety_findings(i)%code, possible)) then
                    j = j + 1
                    safety_findings(j) = safety_findings(i)
                end if
            end do
            n_hidden = n_safety - j
            n_safety = j
            if (is_strict) n_open = count(.not. safety_findings(:n_safety)%marked) + &
                sum(inventory%unmarked) + inventory%unsound + inventory%files - &
                inventory%parsed
        end if
        if (show_inventory) then
            text = safety_inventory_text(inventory)
            call strip_dir(text, dir)
            return
        end if

        if (json) then
            if (deep) then
                text = lint_all_json(language_json(pack(advice, is_import(advice))), n_advice, warnings, n_warnings, &
                    deep_json, deep_count, deep_error)
            else
                text = lint_all_json(language_json(pack(advice, is_import(advice))), n_advice, warnings, n_warnings)
            end if
            text = text(1:len(text) - 1)//',"advice":'// &
                language_json(pack(advice, .not. is_import(advice)))// &
                ',"language":'//language_json(mistakes)//'}'
            if (run_safety) text = text(1:len(text) - 1)//',"safety":'// &
                safety_json(safety_findings, n_safety)//'}'
            text = text//LF
        else if (n_advice + n_warnings + n_mistakes + deep_count + n_safety == 0 .and. &
            deep_status == 0) then
            text = 'no issues found'//LF
            if (n_hidden > 0) tail = hidden_note(n_hidden)
        else
            call out%clear()
            do i = 1, n_mistakes
                call out%add(message_text(mistakes(i)))
            end do
            do i = 1, n_advice
                call out%add(message_text(advice(i)))
            end do
            do i = 1, n_warnings
                write (scratch, '(a,a,i0,a,i0,a,a)') trim(warnings(i)%file), ':', &
                    warnings(i)%line, ':', warnings(i)%column, ': ', &
                    trim(warnings(i)%message)
                call add_line(out, trim(scratch))
            end do
            text = out%str()//safety_text(safety_findings, n_safety)
            if (deep_count > 0) deep_report = deep_json
            if (len(deep_error) > 0) err_text = deep_error//LF
            call out%clear()
            if (any_unused_dummy(warnings, n_warnings)) call add_line(out, &
                'hint: an intentionally unused dummy argument (e.g. an interface'// &
                '-mandated callback parameter) can be silenced with'// &
                ' `associate (unused => arg); end associate`')
            write (scratch, '(4(i0,a))') n_mistakes, ' error(s), ', n_imports, &
                ' unused import(s), ', n_advice - n_imports, ' other advice, ', &
                n_warnings, ' warning(s)'
            call add_line(out, trim(scratch))
            if (deep) then
                write (scratch, '(i0,a)') deep_count, ' deep diagnostic(s)'
                call add_line(out, trim(scratch))
            end if
            if (run_safety) then
                write (scratch, '(i0,a,i0,a)') n_safety_errors, ' safety error(s), ', &
                    n_safety - n_safety_errors, ' safety warning(s)'
                call add_line(out, trim(scratch))
            end if
            tail = out%str()
            if (n_hidden > 0) tail = tail//hidden_note(n_hidden)
        end if
        if (n_open > 0 .and. .not. json) then
            write (scratch, '(a,i0,a,i0,a,i0,a)') 'strict: ', sum(inventory%unmarked), &
                ' unsafe site(s) without a marker, ', inventory%unsound, &
                ' procedure(s) and ', inventory%files - inventory%parsed, &
                ' file(s) that cannot be analysed'
            tail = tail//trim(scratch)//LF
        end if
        if (len(language_reason) > 0) err_text = err_text// &
            'fo lint: not checked:'//LF//language_reason//LF
        if (len(safety_error) > 0) err_text = err_text//safety_error//LF
        if (deep_status > 1) then
            exitcode = 2
        else if (n_advice + n_warnings + n_mistakes + n_safety_errors + n_open > 0 .or. &
            deep_status == 1) then
            exitcode = 1
        end if
        call strip_dir(text, dir)
    end subroutine command_lint

    function language_json(messages) result(text)
        type(message_t), intent(in) :: messages(:)
        character(len=:), allocatable :: text
        type(json_builder_t) :: json
        integer :: i

        call json_array_start(json)
        do i = 1, size(messages)
            call json_object_start(json)
            call json_key_string(json, 'file', messages(i)%file)
            call json_key_int(json, 'line', messages(i)%line)
            call json_key_int(json, 'column', messages(i)%column)
            call json_key_string(json, 'message', messages(i)%reason)
            call json_object_end(json)
        end do
        call json_array_end(json)
        text = json_to_string(json)
    end function language_json

    subroutine drop_known(mistakes, findings, n)
        !! Values, memory and indices are checked by fortcheck too. Its message
        !! about a line stands for the one of the older analysis.
        use fo_lint_safety, only: safety_finding_t
        type(message_t), intent(in) :: mistakes(:)
        type(safety_finding_t), intent(inout) :: findings(:)
        integer, intent(inout) :: n
        integer, parameter :: LAST_CODE = 806
        integer :: i, j, kept

        kept = 0
        do i = 1, n
            if (findings(i)%code <= LAST_CODE) then
                do j = 1, size(mistakes)
                    if (mistakes(j)%file == findings(i)%file .and. &
                        mistakes(j)%line == findings(i)%line) exit
                end do
                if (j <= size(mistakes)) cycle
            end if
            kept = kept + 1
            findings(kept) = findings(i)
        end do
        n = kept
    end subroutine drop_known

    logical function gated(code, possible)
        !! Possible findings of codes whose sampled precision is still below
        !! 90 % are reported only when --possible=CODE or --all asks for them.
        integer, intent(in) :: code
        character(len=*), intent(in), optional :: possible
        character(len=8) :: word

        gated = .false.
        select case (code)
        case (802, 804, 806, 808, 810, 812)
            gated = .true.
        case default
            return
        end select
        if (.not. present(possible)) return
        if (possible == 'all') then
            gated = .false.
            return
        end if
        write (word, '(i0)') code
        gated = index(','//possible//',', ','//trim(word)//',') == 0
    end function gated

    function hidden_note(n) result(text)
        integer, intent(in) :: n
        character(len=:), allocatable :: text
        character(len=96) :: line

        write (line, '(i0,a)') n, ' possible finding(s) not shown; --possible=CODE '// &
            'or --all shows them'
        text = trim(line)//LF
    end function hidden_note

    function repo_relative(path, root) result(relative)
        !! path relative to the project root, also when one of them went
        !! through a symbolic link such as /tmp -> /private/tmp.
        use fo_fs, only: fs_realpath
        character(len=*), intent(in) :: path, root
        character(len=:), allocatable :: relative
        character(len=4096) :: real_root, real_path
        logical :: ok_root, ok_path

        relative = path
        call fs_realpath(root, real_root, ok_root)
        call fs_realpath(path, real_path, ok_path)
        if (ok_root .and. ok_path) then
            if (index(trim(real_path), trim(real_root)//'/') == 1) then
                relative = trim(real_path(len_trim(real_root) + 2:))
                return
            end if
        end if
        if (len(root) > 0) then
            if (index(path, root//'/') == 1) relative = path(len(root) + 2:)
        end if
    end function repo_relative

    function current_dir() result(cwd)
        use fo_process, only: process_getcwd
        character(len=:), allocatable :: cwd
        character(len=4096) :: buffer
        integer :: status

        call process_getcwd(buffer, status)
        cwd = trim(buffer)
    end function current_dir

    logical function any_unused_dummy(warnings, n)
        type(lint_warning_t), intent(in) :: warnings(:)
        integer, intent(in) :: n
        integer :: i

        any_unused_dummy = .false.
        do i = 1, n
            if (index(warnings(i)%message, 'Unused dummy argument') > 0) then
                any_unused_dummy = .true.
                return
            end if
        end do
    end function any_unused_dummy

end module fo_commands
