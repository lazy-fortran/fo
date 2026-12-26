module fo_gfortran_build
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse, &
        fpm_config_allocate, manifest_exe_name, &
        manifest_test_args, manifest_example_name, dep_kind, &
        DEP_PATH, DEP_REGISTRY, valid_manifest_module_name
    use fo_scan, only: scan_provides_name, scan_unit_t, scan_dir, scan_dir_regex, &
        scan_dir_cached, &
        source_defines_module, is_slow_test, &
        MAX_NAME, MAX_PATH
    use fo_dag_bridge, only: build_dag_from_units, dag_find_source_provider, &
        dag_cycle_path
    use fo_dep_update, only: dep_acquire_sources
    use fo_dep_resolve, only: resolved_src_t, resolve_dep_srcs, &
        resolve_dev_dep_srcs, join_path, normalize_path, &
        merge_dep_link_libs
    use fo_registry, only: registry_config_path
    use fo_link_resolve, only: resolve_link_token, build_lib_search_dirs, is_macos
    use fo_stat_memo, only: memo_save, memo_hash_file
    use fo_link_graph, only: link_graph_record
    use fo_link_members, only: link_members_current, link_members_names, &
        link_members_state, link_members_record
    use fo_build_tree, only: native_output_dir, native_profiles_dir, &
        native_record_profile
    use fo_gremlin_execution_view, only: execution_view_copy_app_outputs
    use fo_test_budget, only: test_memory_limit_kb, test_memory_budget_kb, &
        test_memory_default_kb
    use fo_test_index, only: test_index_t, test_index_load, test_index_find
    use fo_fs, only: fs_sleep_ms
    use fo_process, only: process_set_memory_limit, TIMEOUT_MEMORY
    use fo_test_budget, only: test_timeout_seconds, test_budget_seconds, &
        test_wall_cap_seconds, timeout_detail_into, test_policy, test_strict_flaky
    use fo_test_cases, only: CASE_SEP, case_listing_t, case_list, &
        case_matches, case_run_setup, case_filter_add, NO_PROTOCOL_REASON
    use fx_action_cache, only: cache_set_file_hash_hook
    use fo_compdb, only: compdb_write
    use fo_diagnostics, only: COMPILE_DIRECTORY_LINE
    use fx_dag, only: dag_t, dag_find_node, dag_topo_sort, dag_levels
    use fo_remote_cache, only: remote_cache_enabled, remote_cache_fetch, remote_cache_put
    use fortstd_hash, only: sha256_string
    use fortstd_status, only: status_t
    use fortstd_system, only: system_processor, system_set_variable
    use fo_cache, only: cache_t, cache_init, cache_key_for, &
        cache_restore_action, cache_store_action, hash_mod_file, &
        HASH_LEN, cache_digest, cache_file_digest, &
        cache_store_binary, cache_restore_binary, cache_binary_matches
    use fo_compile_inputs, only: include_closure_t, include_closure, &
        source_dir_modules_digest, project_relative, project_relative_into
    use fo_util, only: make_tmpfile, make_sibling_tmpfile, delete_tmpfile, &
        read_text_file, read_text_file_alloc, clean_root_build_artifacts
    use fo_process, only: process_run_logged, process_last_run_meter, &
        process_run_argv_logged, argv_push, argv_push_split, &
        argv_push_split_nl, process_detect_nproc, process_setenv_default, &
        process_start_argv_logged, process_poll_pid, process_cancel_pid
    use fo_lock, only: lock_check
    use fo_fs, only: fs_make_dir, fs_remove_tree, fs_remove_file, fs_append_file, &
        fs_collect_files, fs_collect_mod_dirs, fs_copy_exec, &
        fs_find_executable, fs_rename, fs_mkdir_excl, fs_identity, fs_path_is_absolute, &
        fs_is_windows, fs_realpath, fs_archive_matches
    use fo_progress, only: progress_begin, progress_step, progress_end, &
        progress_note
    use fo_compiler_dialect, only: compiler_dialect, compiler_dialect_t, &
        selected_compiler_command, COMPILER_NVFORTRAN, COMPILER_IFX, &
        COMPILER_FLANG, COMPILER_GFORTRAN
    use fo_compiler_flags, only: append_array_temporary_warning_flag, append_pipe_flag
    use fo_linker_policy, only: select_linker
    use fo_macho_image, only: macho_image_valid
    use fo_pe_image, only: pe_image_valid
    use fo_capabilities, only: compiler_supports_section_splitting
    use fo_external_modules, only: collect_external_module_dirs
    use fo_build_stamp, only: build_stamp_matches, build_stamp_quick_matches, &
        build_stamp_save, build_stamp_prepared
    use fo_compiler_memo, only: compiler_memo_load, compiler_memo_save
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, c_long_long, &
        c_size_t
    use, intrinsic :: iso_fortran_env, only: error_unit, int64
    use fo_reserve, only: reserve
    implicit none
    private

    !! OpenMP threads each concurrently running test may use; 0 outside a
    !! concurrent team. Set before the team starts and only read inside it.
    integer, save :: team_omp_threads = 0
    !> Cases finished so far in the running team, for the per-case lines.
    integer, save :: team_cases_done = 0
    character(len=512), save :: detected_fc = ''
    character(len=512), save :: detected_fc_path = ''
    logical, save :: detected_fc_is_executable = .false.
    character(len=512), save :: detected_compiler = ''
    character(len=HASH_LEN), save :: detected_tool_key = ''
    character(len=HASH_LEN), save :: cxx_runtime_tool = ''
    character(len=16), save :: cxx_runtime = ''
    !! The header the compiler driver pre-includes into every compile, as
    !! it said for the driver identity preinclude_driver; blank for none.
    character(len=HASH_LEN), save :: preinclude_driver = ''
    character(len=512), save :: preinclude_path = ''
    !> The flags the current build was asked for, kept so the baseline can add
    !> its debug-info diet (`-g0`) without overwriting a caller's `-g`.
    !> `--debug` and `--asan` arrive here as request flags, the same reason
    !> fpm's own profile flags have to be visible to the compile path.
    character(len=512), save :: build_request_flags = ''

    type, private :: test_link_inputs_t
        character(len=512), allocatable :: objects(:)
        character(len=:), allocatable :: flags
        character(len=HASH_LEN) :: digest = ''
        !! The same without the content of the library's members, '' when it is
        !! not linked as an archive.
        character(len=HASH_LEN) :: fixed_digest = ''
    end type test_link_inputs_t

    type, private :: current_test_t
        !! One selected test: what to run, where its log went, how it ended.
        character(len=MAX_PATH) :: name = ''
        character(len=MAX_PATH) :: bin = ''
        character(len=512) :: log = ''
        character(len=:), allocatable :: args
        integer :: exit = 0
        integer :: rerun_exit = 0
        real :: secs = 0.0
        real :: cpu_secs = -1.0
        !! Peak resident memory (kB) and bytes written; -1 where unknown.
        integer(8) :: peak_kb = -1, write_bytes = -1
        !! The limit that ended a run with exit 124 (fo_process TIMEOUT_*).
        integer :: timeout_kind = 0
        !! Memory (kB) the case reserves against the admission budget.
        integer(8) :: need_kb = 0
        logical :: flaky = .false.
        logical :: ran = .false.
        !! Project-relative source, for the test-group match of its policy.
        character(len=MAX_PATH) :: source = ''
        !! One listed case of the executable (expand_current_cases): the
        !! adapter's per-process environment, `;`-prefixed.
        character(len=:), allocatable :: case_env
        !! Retries after a failure, and the SLOW bounds (test_policy).
        integer :: retries = 0
        integer :: slow_period = 0
        integer :: slow_after = 0
    end type current_test_t

    public :: gfortran_build, gfortran_test
    public :: gfortran_run_tests
    public :: gfortran_app_source_name, gfortran_test_source_name
    public :: scan_project_app_units, scan_project_test_units
    public :: test_source_eligible, scanned_dispatcher_available
    public :: unit_has_dispatcher_marker
    public :: source_has_marker, dispatch_target
    public :: gfortran_selected_test_names
    public :: native_compile_units, native_link_target, native_archive_target
    public :: native_compile_actions, native_link_exact
    public :: native_run_test, write_test_result_line
    public :: make_obj_path

    character(len=1), parameter :: NO_MODULE_OUTPUTS(0) = [character(len=1) ::]

    type :: source_interfaces_t
        character(len=MAX_NAME), allocatable :: modules(:)
        character(len=2 * MAX_NAME + 1), allocatable :: submodules(:)
    end type source_interfaces_t

    type, public :: native_action_t
        !! One declared compile action: language ('Fortran', 'C', 'CXX'), the
        !! compiler executable, the newline-separated tokens placed after `-c`,
        !! the Fortran module output directory and the newline-separated
        !! module search directories (empty for C and C++).
        character(len=:), allocatable :: language, compiler, argv, mod_dir, search
    end type native_action_t

    type :: node_text_t
        character(len=:), allocatable :: s
    end type node_text_t

    type :: node_dirs_t
        character(len=512), allocatable :: d(:)
    end type node_dirs_t

    type :: key_inputs_memo_t
        !! What source_key_inputs learnt during one build. Never kept across
        !! builds: a resident process (MCP, Gremlin) would miss a module file
        !! or header search directory that appeared in between.
        character(len=MAX_PATH) :: dir = ''
        character(len=HASH_LEN) :: module_files = ''
        logical :: dir_known = .false.
        integer :: n_chains = 0
        type(node_text_t) :: chain_tokens(8)
        type(node_dirs_t) :: chains(8)
    end type key_inputs_memo_t

    type :: compile_includes_t
        !! The module and include options of a project's compiles, and what
        !! decides whether their results are shared by other checkouts.
        character(len=:), allocatable :: absolute, relative, baseline
        logical :: shared = .false.
    end type compile_includes_t

    type :: compile_call_t
        !! How the compiler gets one source, and the key of what it reads.
        character(len=:), allocatable :: source, tokens, key_text
        logical :: relocatable = .false.
        logical :: cacheable = .true.
    end type compile_call_t

    !! Memory admission of the running test team (#364): budget and the sum
    !! of the reservations of the cases that run, in kB.
    integer(8), save :: memory_budget_kb = 0, memory_in_use_kb = 0


    character(len=*), parameter :: ARCHIVE_ENVIRONMENT = 'ZERO_AR_DATE=1'

    !! One ar run: its inputs, its private stage and, once started, its pid.
    type :: archive_job_t
        logical :: started = .false.
        integer :: pid = 0
        integer :: n_objects = 0
        integer :: cache_rc = 1
        character(len=:), allocatable :: key, objects_text, final_path
        character(len=:), allocatable :: stage_dir, stage_archive, ready_archive, ar_log
        character(len=HASH_LEN) :: archive_action = ''
        character(len=512), allocatable :: objects(:)
        type(cache_t) :: archive_cache
    end type archive_job_t

    !! The library archive started while the program units still compile.
    type(archive_job_t), save :: pending_archive

contains

    subroutine native_run_test(cwd, binary, args, log_file, exitcode)
        character(len=*), intent(in) :: cwd, binary, args, log_file
        integer, intent(out) :: exitcode
        type(fpm_config_t), allocatable :: config
        call fpm_config_allocate(config)
        call run_test_binary(cwd, binary, args, log_file, config, .false., exitcode)
    end subroutine native_run_test

    subroutine native_compile_units(project_dir, units, flags, includes, &
            mod_dir, obj_dir, log_file, exitcode, n_compiled, compile_database)
        character(len=*), intent(in) :: project_dir, flags(:), includes(:)
        character(len=*), intent(in) :: mod_dir, obj_dir, log_file
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(out) :: exitcode, n_compiled
        character(len=*), intent(in) :: compile_database
        type(fpm_config_t), allocatable :: config
        character(len=512), allocatable :: objects(:), dep_objects(:), dirs(:)
        logical, allocatable :: programs(:)
        character(len=512) :: compiler
        integer :: n_objects

        exitcode = 1
        n_compiled = 0
        if (size(units) /= size(flags)) return
        call fpm_config_allocate(config)
        allocate (dep_objects(0), dirs(size(includes)))
        dirs(:) = includes
        call cache_set_file_hash_hook(memo_hash_file)
        call detect_compiler(compiler)
        call resolve_fc_executable(fc_command())
        call fs_make_dir(mod_dir)
        call fs_make_dir(obj_dir)
        call compile_sources(project_dir, '.fo-no-scan', '.fo-no-scan', &
            '.fo-no-scan', .false., mod_dir, obj_dir, dirs, size(includes), &
            dep_objects, 0, log_file, objects, n_objects, programs, &
            exitcode, n_compiled, '', compiler, .true., config, &
            declared_units=units, declared_flags=flags, &
            compile_database=compile_database)
        call memo_save()
    end subroutine native_compile_units

    subroutine native_link_target(project_dir, objects, libraries, flags, &
            output, log_file, exitcode)
        character(len=*), intent(in) :: project_dir, flags, output, log_file
        character(len=512), intent(in) :: objects(:)
        character(len=128), intent(in) :: libraries(:)
        integer, intent(out) :: exitcode
        character(len=512), allocatable :: empty(:)
        character(len=HASH_LEN) :: base_digest
        type(cache_t) :: cache
        integer :: ierr

        exitcode = 1
        if (size(objects) == 0) return
        allocate (empty(0))
        if (size(libraries) > 0) then
            ! Named external libraries use the declared GNU search policy. Until
            ! their exact selected files are frozen, do not reuse a link action
            ! keyed by FPM's different static-library preference.
            call link_binary(project_dir, objects(1), objects(2:), &
                size(objects) - 1, empty, 0, libraries, size(libraries), &
                output, log_file, exitcode, flags, exact_flags=.true.)
            return
        end if
        call cache_init(cache, ierr)
        call link_base_digest(project_dir, objects(2:), size(objects) - 1, &
            empty, 0, libraries, size(libraries), base_digest)
        call link_binary(project_dir, objects(1), objects(2:), &
            size(objects) - 1, empty, 0, libraries, size(libraries), &
            output, log_file, exitcode, flags, cache, base_digest, &
            exact_flags=.true.)
    end subroutine native_link_target

    subroutine native_archive_target(project_dir, objects, output, log_file, exitcode)
        character(len=*), intent(in) :: project_dir, output, log_file
        character(len=512), intent(in) :: objects(:)
        integer, intent(out) :: exitcode
        character(len=512) :: archive, member
        character(len=HASH_LEN), allocatable :: parts(:)
        character(len=HASH_LEN) :: content_key, action
        character(len=512) :: archive_parts(3)
        type(cache_t) :: cache
        integer :: i, status
        logical :: valid

        ! Include both member names and bytes, in order. The shared archive
        ! producer records only its independently validated private stage.
        allocate (parts(2 * size(objects)))
        do i = 1, size(objects)
            call archive_member_name(objects(i), member)
            call text_digest(trim(member), parts(2*i - 1))
            call cache_file_digest(objects(i), parts(2*i))
        end do
        content_key = cache_digest(parts, size(parts))
        archive_parts(1) = 'fo-archive-2:ZERO_AR_DATE=1'
        archive_parts(2) = content_key
        archive_parts(3) = compiler_tool_key('ar')
        action = cache_digest(archive_parts, 3)
        call cache_init(cache, status)
        valid = .false.
        if (status == 0) call cache_binary_matches(cache, action, output, valid)
        if (.not. valid .and. status == 0) &
            call cache_restore_binary(cache, action, output, valid)
        exitcode = 0
        if (valid) return
        call archive_objects(project_dir, objects, size(objects), archive, &
            log_file, exitcode, content_key)
        if (exitcode /= 0) return
        exitcode = fs_rename(trim(archive), output)
        call remove_ephemeral_link_artifact(archive)
    end subroutine native_archive_target

    subroutine native_compile_actions(project_dir, units, actions, obj_dir, &
            log_file, exitcode, n_compiled)
        !! Compile declared sources, each with its own compiler, command
        !! tokens, module output directory and module search directories. The
        !! action cache, the module-interface cutoff and the parallel level
        !! scheduler are those of native_compile_units.
        character(len=*), intent(in) :: project_dir, obj_dir, log_file
        type(scan_unit_t), intent(in) :: units(:)
        type(native_action_t), intent(in) :: actions(:)
        integer, intent(out) :: exitcode, n_compiled
        type(fpm_config_t), allocatable :: config
        character(len=512), allocatable :: objects(:), dep_objects(:), dirs(:)
        character(len=4096), allocatable :: flags(:)
        logical, allocatable :: programs(:)
        integer :: n_objects

        exitcode = 1
        n_compiled = 0
        if (size(units) /= size(actions)) return
        call fpm_config_allocate(config)
        allocate (dep_objects(0), dirs(0), flags(size(units)))
        flags = ''
        call cache_set_file_hash_hook(memo_hash_file)
        call fs_make_dir(obj_dir)
        call compile_sources(project_dir, '.fo-no-scan', '.fo-no-scan', &
            '.fo-no-scan', .false., obj_dir, obj_dir, dirs, 0, dep_objects, 0, &
            log_file, objects, n_objects, programs, exitcode, n_compiled, '', &
            'native-cmake', .true., config, declared_units=units, &
            declared_flags=flags, declared_actions=actions)
        call memo_save()
    end subroutine native_compile_actions

    subroutine native_link_exact(cwd, compiler, argv, inputs, output, log_file, &
            exitcode)
        !! Link with the exact compiler driver and argv tokens (newline
        !! separated, without `-o <output>`). The link is an action keyed by
        !! the tokens and the content of the `inputs` files (newline
        !! separated); an output that is already that action's result stays.
        character(len=*), intent(in) :: cwd, compiler, argv, inputs, output
        character(len=*), intent(in) :: log_file
        integer, intent(out) :: exitcode
        character(len=:), allocatable :: packed, effective_argv, link_environment
        character(len=HASH_LEN), allocatable :: parts(:)
        character(len=HASH_LEN) :: action_id
        character(len=1024) :: stage_dir, staged_output, canonical_cwd
        type(cache_t) :: cache
        integer :: n_args, n, start, i, cache_ierr, reserve_rc, store_ierr
        logical :: restored, valid_image, do_cache, resolved

        exitcode = 1
        effective_argv = argv
        link_environment = ''
        if (is_macos() .and. cache_relocatable(.false.)) then
            call fs_realpath(cwd, canonical_cwd, resolved)
            if (.not. resolved) return
            ! Mach-O OSO symbols otherwise retain absolute object paths and
            ! mtimes even when all compiler debug records are relocatable.
            effective_argv = argv//achar(10)//'-Wl,-oso_prefix,'// &
                trim(canonical_cwd)//'/'
            link_environment = 'ZERO_AR_DATE=1'
        end if
        call cache_init(cache, cache_ierr)
        do_cache = cache_ierr == 0
        if (do_cache) then
            n = 0
            allocate (parts(3 + count_char(inputs, achar(10)) + 1))
            parts(1) = memo_tool_key(compiler)
            if (len(link_environment) > 0) then
                call text_digest(effective_argv//achar(10)//link_environment, parts(2))
            else
                call text_digest(argv, parts(2))
            end if
            parts(3) = 'fo-cmake-link-1'
            n = 3
            start = 1
            do i = 1, len(inputs) + 1
                if (i <= len(inputs)) then
                    if (inputs(i:i) /= achar(10)) cycle
                end if
                if (i > start) then
                    n = n + 1
                    call cache_file_digest(inputs(start:i - 1), parts(n))
                end if
                start = i + 1
            end do
            action_id = cache_digest(parts, n)
            call cache_binary_matches(cache, action_id, output, restored)
            if (restored) then
                call native_image_valid(output, valid_image)
                if (valid_image) then
                    exitcode = 0
                    return
                end if
            end if
        end if
        call reserve_link_stage(output, stage_dir, staged_output, reserve_rc)
        if (reserve_rc /= 0) then
            call append_artifact_error(log_file, &
                'fo: could not reserve executable staging directory')
            return
        end if
        n_args = 0
        call argv_push(packed, n_args, compiler)
        call argv_push_split_nl(packed, n_args, effective_argv)
        call argv_push(packed, n_args, '-o')
        call argv_push(packed, n_args, staged_output)
        call process_run_argv_logged(cwd, packed, n_args, log_file, .true., &
            build_timeout_seconds(), exitcode, env_extra=link_environment)
        if (exitcode == 124) call append_build_hang_hint(log_file, &
            'link of '//trim(output), build_timeout_seconds())
        if (exitcode == 0) then
            call native_image_valid(staged_output, valid_image)
            if (.not. valid_image) then
                call append_artifact_error(log_file, &
                    'fo: linker output is not a valid executable image')
                exitcode = 1
            end if
        end if
        if (exitcode == 0) then
            if (do_cache) call cache_store_binary(cache, action_id, staged_output, &
                store_ierr)
            if (fs_rename(trim(staged_output), trim(output)) /= 0) then
                call append_artifact_error(log_file, &
                    'fo: could not atomically publish executable')
                exitcode = 1
            end if
        end if
        call fs_remove_tree(trim(stage_dir))
    end subroutine native_link_exact

    integer function count_char(text, ch) result(n)
        character(len=*), intent(in) :: text
        character(len=1), intent(in) :: ch
        integer :: i

        n = 0
        do i = 1, len(text)
            if (text(i:i) == ch) n = n + 1
        end do
    end function count_char

    subroutine text_digest(text, key)
        !! Content digest of text of any length (newlines and blanks kept).
        !! The length is a part of its own: chunk padding cannot stand in
        !! for trailing blanks.
        character(len=*), intent(in) :: text
        character(len=HASH_LEN), intent(out) :: key
        character(len=256), allocatable :: parts(:)
        integer :: n, i, j

        n = max(1, (len(text) + 255)/256)
        allocate (parts(n + 1))
        parts = ''
        write (parts(n + 1), '(a,i0)') 'length ', len(text)
        do i = 1, n
            parts(i) = text((i - 1)*256 + 1:min(len(text), i*256))
            do j = 1, len(parts(i))
                if (parts(i)(j:j) == ' ') parts(i)(j:j) = achar(1)
            end do
        end do
        key = cache_digest(parts, n + 1)
    end subroutine text_digest

    function memo_tool_key(command) result(key)
        character(len=*), intent(in) :: command
        character(len=HASH_LEN) :: key
        character(len=512), save :: known(16) = ''
        character(len=HASH_LEN), save :: keys(16) = ''
        integer, save :: n_known = 0
        integer :: i

        do i = 1, n_known
            if (trim(known(i)) /= command) cycle
            key = keys(i)
            return
        end do
        key = compiler_tool_key(command)
        if (n_known >= size(known)) return
        n_known = n_known + 1
        known(n_known) = command
        keys(n_known) = key
    end function memo_tool_key

    subroutine prepare_action_node(act, source, obj_path, obj_dir, cwd, tokens, &
            compiler, key_text, location, depfile, dirs, mod_dir, is_fortran, ierr)
        !! Command tokens, cache identity and module directories of one
        !! declared action. Output and module directories are not part of the
        !! identity and include directories become ordinals: what they
        !! resolve to (included files, used module interfaces) is keyed by
        !! content. The source argument is part of it because compilers embed
        !! it in the object (gfortran in runtime error messages even without
        !! -g), and so is the compile directory with debug information. With
        !! FO_CACHE_RELOCATABLE=1 a source below cwd is passed relative to it
        !! (`location` returns that argument), debug paths are mapped by
        !! -fdebug-prefix-map=cwd=. and -gno-record-gcc-switches keeps option
        !! paths out of the debug producer, so a copied tree reuses results.
        !! `-march=native` style options add the host CPU identity. C and C++
        !! write a dependency file whose headers are keyed by content.
        type(native_action_t), intent(in) :: act
        character(len=*), intent(in) :: source, obj_path, obj_dir, cwd
        character(len=:), allocatable, intent(inout) :: tokens, compiler
        character(len=:), allocatable, intent(inout) :: key_text, location
        character(len=:), allocatable, intent(inout) :: depfile, mod_dir
        character(len=512), allocatable, intent(inout) :: dirs(:)
        logical, intent(out) :: is_fortran
        integer, intent(out) :: ierr
        character(len=1), parameter :: nl = achar(10)
        character(len=HASH_LEN) :: digest
        character(len=:), allocatable :: extension, normalized
        integer :: dot, n, start, i, n_source
        logical :: preprocessed, debug_info, relocatable

        ierr = 1
        is_fortran = act%language == 'Fortran'
        compiler = act%compiler
        mod_dir = obj_dir
        if (is_fortran) mod_dir = act%mod_dir
        if (len(compiler) == 0 .or. len(mod_dir) == 0) return
        tokens = act%argv
        depfile = ''
        extension = ''
        ! Callers pass fixed-length names: trailing blanks are not part of
        ! the source argument, and their number would key the location.
        n_source = len_trim(source)
        dot = index(source(:n_source), '.', back=.true.)
        if (dot > 0) extension = source(dot + 1:n_source)
        preprocessed = .false.
        if (is_fortran) then
            preprocessed = index(nl//act%argv//nl, nl//'-cpp'//nl) > 0
            if (len(extension) > 0) preprocessed = preprocessed .or. &
                extension(1:1) == 'F'
        end if
        if (.not. is_fortran) then
            depfile = trim(obj_path)//'.d'
            tokens = tokens//nl//'-MD'//nl//'-MF'//nl//depfile//nl//'-MT'//nl// &
                trim(obj_path)
        end if
        call location_free_tokens(act%argv, normalized, debug_info)
        location = source(:n_source)
        relocatable = cache_relocatable(.false.)
        if (relocatable) then
            if (n_source > len(cwd) + 1) then
                if (source(1:len(cwd) + 1) == cwd//'/') &
                    location = source(len(cwd) + 2:n_source)
            end if
            ! External dependencies retain their exact source argument, but
            ! their debug compilation directory is also mapped. Otherwise a
            ! shared external source misses solely because its consumer moved.
            ! The debug producer string would record absolute -J/-I options.
            if (debug_info) then
                tokens = tokens//nl//'-fdebug-prefix-map='//cwd//'=.'//nl// &
                    '-gno-record-gcc-switches'
                normalized = normalized//nl//'-fdebug-prefix-map=<cwd>=.'//nl// &
                    '-gno-record-gcc-switches'
                ! Darwin's assembler constructs its own DWARF line table;
                ! GCC's prefix map only changes the compiler's debug records.
                if (is_macos()) then
                    tokens = tokens//nl//'-Wa,-fdebug-compilation-dir=.'
                    normalized = normalized//nl//'-Wa,-fdebug-compilation-dir=.'
                end if
            end if
        else if (debug_info) then
            normalized = normalized//nl//'debug-cwd'//nl//cwd
        end if
        normalized = normalized//nl//'source-argument'//nl//location
        if (index(act%argv, '=native') > 0) normalized = normalized//nl// &
            'host-cpu'//nl//host_cpu_identity()
        call text_digest(act%language//nl//memo_tool_key(compiler)//nl// &
            normalized, digest)
        key_text = 'native-cmake-v2 '//digest
        n = 0
        if (len(act%search) > 0) n = count_char(act%search, nl) + 1
        if (allocated(dirs)) deallocate (dirs)
        allocate (dirs(n))
        n = 0
        start = 1
        do i = 1, len(act%search) + 1
            if (i <= len(act%search)) then
                if (act%search(i:i) /= nl) cycle
            end if
            if (i > start) then
                if (i - start > 512) return
                n = n + 1
                dirs(n) = act%search(start:i - 1)
            end if
            start = i + 1
        end do
        if (n < size(dirs)) dirs = dirs(1:n)
        ierr = 0
    end subroutine prepare_action_node

    logical function cache_relocatable(by_default) result(enabled)
        !! Whether results are shared by checkouts at different paths.
        !! FO_CACHE_RELOCATABLE=1 or 0 decides. Without it fpm projects do,
        !! and CMake projects keep the paths their own build passes.
        logical, intent(in) :: by_default
        character(len=8) :: value
        integer :: status

        call get_environment_variable('FO_CACHE_RELOCATABLE', value, status=status)
        enabled = by_default
        if (status == 0 .and. len_trim(value) > 0) enabled = trim(value) == '1'
    end function cache_relocatable

    function host_cpu_identity() result(identity)
        !! What `-march=native`/`-mtune=native` resolve from. Where the system
        !! does not tell, the identity is unique to this process, so such an
        !! action is never shared. Called only from serial code; memoized.
        character(len=:), allocatable :: identity
        character(len=:), allocatable, save :: known
        character(len=100) :: line
        type(status_t) :: status
        integer :: stamp(8)
        integer(int64) :: clock

        if (allocated(known)) then
            identity = known
            return
        end if
        call system_processor(identity, status)
        if (.not. status%ok()) then
            call date_and_time(values=stamp)
            call system_clock(clock)
            write (line, '(8i0,a,i0)') stamp, ':', clock
            identity = 'unknown:'//trim(line)
        end if
        known = identity
    end function host_cpu_identity

    subroutine location_free_tokens(argv, normalized, debug_info)
        !! Newline-separated compile tokens without location: module output
        !! directory options lose their directory, include directory options
        !! become `-I#k` in their order. Every other token is kept verbatim,
        !! so a location it carries (a define, a prefix map) stays keyed.
        !! debug_info: a `-g` option other than `-g0` is present.
        character(len=*), intent(in) :: argv
        character(len=:), allocatable, intent(out) :: normalized
        logical, intent(out) :: debug_info
        character(len=1), parameter :: nl = achar(10)
        character(len=:), allocatable :: word
        character(len=16) :: ordinal
        integer :: i, start, n_include
        logical :: drop_next, ordinal_next

        normalized = ''
        debug_info = .false.
        drop_next = .false.
        ordinal_next = .false.
        n_include = 0
        start = 1
        do i = 1, len(argv) + 1
            if (i <= len(argv)) then
                if (argv(i:i) /= nl) cycle
            end if
            word = argv(start:i - 1)
            start = i + 1
            if (len(word) == 0) cycle
            if (drop_next) then
                drop_next = .false.
                cycle
            end if
            if (ordinal_next) then
                ordinal_next = .false.
                cycle
            end if
            select case (word)
            case ('-J', '-module', '-module-dir', '-mdir')
                normalized = normalized//nl//word
                drop_next = .true.
                cycle
            case ('-I', '-isystem', '-iquote', '-idirafter')
                n_include = n_include + 1
                write (ordinal, '(i0)') n_include
                normalized = normalized//nl//word//'#'//trim(ordinal)
                ordinal_next = .true.
                cycle
            end select
            if (len(word) > 2) then
                if (word(1:2) == '-J') then
                    normalized = normalized//nl//'-J'
                    cycle
                end if
                if (word(1:2) == '-I') then
                    n_include = n_include + 1
                    write (ordinal, '(i0)') n_include
                    normalized = normalized//nl//'-I#'//trim(ordinal)
                    cycle
                end if
            end if
            if (word(1:min(2, len(word))) == '-g' .and. word /= '-g0') &
                debug_info = .true.
            normalized = normalized//nl//word
        end do
    end subroutine location_free_tokens

    subroutine depfile_digest(depfile, digest)
        !! Digest over the content of the files a compiler dependency file
        !! lists, or a marker when it does not exist yet.
        character(len=*), intent(in) :: depfile
        character(len=HASH_LEN), intent(out) :: digest
        character(len=:), allocatable :: text, word
        character(len=HASH_LEN), allocatable :: hashes(:)
        integer :: unit, ios, file_size, i, n
        logical :: first_word
        character(len=1) :: ch

        digest = 'no-depfile'
        inquire (file=depfile, size=file_size, iostat=ios)
        if (ios /= 0 .or. file_size < 1) return
        allocate (character(len=file_size) :: text)
        open (newunit=unit, file=depfile, status='old', action='read', &
            access='stream', form='unformatted', iostat=ios)
        if (ios /= 0) return
        read (unit, iostat=ios) text
        close (unit)
        if (ios /= 0) return
        allocate (hashes(16))
        n = 0
        word = ''
        first_word = .true.
        i = 1
        do while (i <= len(text) + 1)
            ch = achar(10)
            if (i <= len(text)) ch = text(i:i)
            if (ch == achar(92) .and. i < len(text)) then
                if (text(i + 1:i + 1) == ' ') then
                    word = word//' '
                    i = i + 2
                    cycle
                else if (text(i + 1:i + 1) == achar(10)) then
                    ch = ' '
                    i = i + 1
                end if
            end if
            if (ch == ' ' .or. ch == achar(10) .or. ch == achar(9) .or. &
                ch == achar(13)) then
                if (len(word) > 0) then
                    if (first_word) then
                        first_word = .false.
                    else
                        if (n == size(hashes)) hashes = [hashes, hashes]
                        n = n + 1
                        call cache_file_digest(word, hashes(n))
                    end if
                    word = ''
                end if
            else
                word = word//ch
            end if
            i = i + 1
        end do
        digest = cache_digest(hashes, max(n, 0))
    end subroutine depfile_digest

    subroutine scan_header_dependencies(project_dir, compiler, tokens, source, &
            depfile)
        !! Write the dependency file of a C/C++ action without compiling it:
        !! the action's own command (whose tokens request the dependency
        !! file) stopped after preprocessing. It lists exactly the headers
        !! the compile would read from this tree, so a fresh build tree keys
        !! the action by their content like a rebuilt one. On failure no
        !! dependency file is left and the action stays a miss.
        character(len=*), intent(in) :: project_dir, compiler, tokens, source
        character(len=*), intent(in) :: depfile
        character(len=:), allocatable :: packed
        character(len=MAX_PATH) :: log_file
        integer :: n_args, exitcode

        !$omp critical (fo_compile_command)
        n_args = 0
        call argv_push(packed, n_args, compiler)
        call argv_push_split_nl(packed, n_args, tokens)
        call argv_push(packed, n_args, '-E')
        call argv_push(packed, n_args, '-o')
        call argv_push(packed, n_args, '/dev/null')
        call argv_push(packed, n_args, source)
        !$omp end critical (fo_compile_command)
        call make_tmpfile('fo_depscan', log_file)
        call process_run_argv_logged(project_dir, packed, n_args, log_file, &
            .false., build_timeout_seconds(), exitcode)
        call delete_tmpfile(log_file)
        if (exitcode /= 0) call fs_remove_file(depfile)
    end subroutine scan_header_dependencies

    subroutine unit_cache_key(units, n_units, dag, filename, mod_keys, dirs, &
            module_dir, compiler, key_text, depfile, key, complete)
        !! Action key of one source: its content (and Fortran includes), the
        !! compiler and flags identity, the interface keys of the modules it
        !! uses and, when a dependency file is declared, its header content.
        !! A module no project source provides counts wherever the compiler
        !! may find it, in module_dir as in dirs.
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        type(dag_t), intent(in) :: dag
        character(len=*), intent(in) :: filename, module_dir, compiler, key_text
        character(len=*), intent(in) :: depfile
        character(len=HASH_LEN), intent(in) :: mod_keys(:)
        character(len=512), intent(in) :: dirs(:)
        character(len=HASH_LEN), intent(out) :: key
        logical, intent(out) :: complete
        character(len=HASH_LEN), allocatable :: dep_keys(:)
        character(len=HASH_LEN) :: headers
        integer :: n_dep

        key = ''
        call collect_dep_keys_source_order(units, n_units, dag, filename, &
            mod_keys, dirs, size(dirs), dep_keys, n_dep, complete, module_dir)
        if (.not. complete) return
        headers = ''
        if (len(depfile) > 0) call depfile_digest(depfile, headers)
        key = cache_key_for(filename, compiler, trim(key_text)//headers, &
            dep_keys, n_dep, include_dirs=dirs)
        if (len_trim(key) == 0) complete = .false.
    end subroutine unit_cache_key

    subroutine source_key_inputs(project_dir, source, dirs, tokens, memo, closure, &
            module_files)
        !! What the compile of source reads beyond the source-tree digest:
        !! its includes as gfortran resolves them, asked for its search list
        !! with these command tokens only when an include is not found in
        !! dirs, and the module files next to the source. Serial code only.
        character(len=*), intent(in) :: project_dir, source, tokens
        character(len=512), intent(in) :: dirs(:)
        type(key_inputs_memo_t), intent(inout) :: memo
        type(include_closure_t), intent(out) :: closure
        character(len=HASH_LEN), intent(out) :: module_files
        character(len=512), allocatable :: chain(:)
        character(len=MAX_PATH) :: dir
        logical :: chain_known

        allocate (chain(0))
        call include_closure(source, project_dir, dirs, chain, .false., closure)
        if (closure%unresolved) then
            call compiler_include_chain(project_dir, tokens, memo, chain, chain_known)
            ! Still unresolved when gfortran did not tell its search list:
            ! the caller must not cache the action.
            call include_closure(source, project_dir, dirs, chain, chain_known, &
                closure)
        end if
        dir = source(:max(1, index(source, '/', back=.true.) - 1))
        if (.not. memo%dir_known .or. dir /= memo%dir) then
            memo%module_files = source_dir_modules_digest(trim(dir))
            memo%dir = dir
            memo%dir_known = .true.
        end if
        module_files = memo%module_files
    end subroutine source_key_inputs

    subroutine compile_includes(project_dir, mod_dir, dep_includes, may_share, &
            includes)
        !! Module and include options below project_dir, also relative to it
        !! when the results of gfortran compiles may be shared. Serial code only.
        character(len=*), intent(in) :: project_dir, mod_dir
        character(len=512), intent(in) :: dep_includes(:)
        logical, intent(in) :: may_share
        type(compile_includes_t), intent(out) :: includes
        type(compiler_dialect_t) :: dialect
        character(len=512) :: relative(size(dep_includes))
        integer :: i

        call make_includes_flag(mod_dir, dep_includes, size(dep_includes), &
            includes%absolute)
        call fc_base_flags_into(includes%baseline)
        includes%relative = ''
        dialect = compiler_dialect(fc_command())
        includes%shared = may_share .and. cache_relocatable(.true.) .and. &
            dialect%kind == COMPILER_GFORTRAN
        if (.not. includes%shared) return
        do i = 1, size(relative)
            relative(i) = project_relative(dep_includes(i), project_dir)
        end do
        call make_includes_flag(project_relative(mod_dir, project_dir), relative, &
            size(relative), includes%relative)
    end subroutine compile_includes

    subroutine plan_compile(project_dir, source, project_flags, flags_key, includes, &
            dirs, memo, plan)
        !! Arguments and key text of one compile of an fpm source, relative to
        !! the project root where every checkout then gets the same object.
        !! flags_key names the compiler policy and project_flags. The caller
        !! adds the interfaces the source uses. Serial code only.
        character(len=*), intent(in) :: project_dir, source, project_flags, flags_key
        type(compile_includes_t), intent(in) :: includes
        character(len=512), intent(in) :: dirs(:)
        type(key_inputs_memo_t), intent(inout) :: memo
        type(compile_call_t), intent(out) :: plan
        integer, parameter :: MAX_KEY_TEXT = 3072
        type(include_closure_t) :: closure
        character(len=HASH_LEN) :: module_files
        character(len=:), allocatable :: key_tokens, debug_options, context, relative
        logical :: debug_info

        plan%source = source
        plan%tokens = with_user_flags(includes%absolute, project_flags)
        call source_key_inputs(project_dir, source, dirs, plan%tokens, memo, closure, &
            module_files)
        plan%cacheable = .not. closure%unresolved
        ! A date or time macro gives every compile another object.
        if (includes%shared .and. .not. closure%time_macros) then
            relative = project_relative(source, project_dir)
            plan%relocatable = location_free_compile( &
                includes%baseline//' '//project_flags, includes%relative, relative, &
                project_dir)
        end if
        if (plan%relocatable) then
            plan%source = relative
            plan%tokens = with_user_flags(includes%relative, project_flags)
            ! Debug information records the compile directory, the one
            ! absolute path left. Mapped whatever the flags say, so no
            ! overlooked debug option can leave it in a shared object.
            debug_options = ''
            if (is_macos()) then
                ! Darwin's assembler writes its own line table.
                call location_free_tokens(plan%tokens, key_tokens, debug_info)
                if (debug_info) debug_options = new_line('a')// &
                    '-Wa,-fdebug-compilation-dir=.'
            end if
            key_tokens = plan%tokens//new_line('a')// &
                '-fdebug-prefix-map=<root>=.'//debug_options
            plan%tokens = plan%tokens//new_line('a')//'-fdebug-prefix-map='// &
                trim(project_dir)//'=.'//debug_options
            context = relocatable_compile_context(plan%source, key_tokens)
        else
            context = source_compile_context(source, project_dir, plan%tokens)
        end if
        plan%key_text = flags_key//new_line('a')//'source-context:'//context// &
            key_inputs_text(closure, module_files, plan%relocatable)
        if (len(plan%key_text) > MAX_KEY_TEXT) then
            ! Never cut the inputs off a long key text.
            call text_digest(plan%key_text, module_files)
            plan%key_text = 'long-key-text:'//module_files
        end if
    end subroutine plan_compile

    function key_inputs_text(closure, module_files, relocatable) result(text)
        !! Key text of source_key_inputs. The includes count when the action
        !! is relocatable, because their names reach the object through
        !! __FILE__ and debug information, and otherwise only when the
        !! compiler reads another file than the source-tree digest holds, so
        !! that every other key stays what it was.
        type(include_closure_t), intent(in) :: closure
        character(len=HASH_LEN), intent(in) :: module_files
        logical, intent(in) :: relocatable
        character(len=:), allocatable :: text

        text = ''
        if ((relocatable .or. closure%differs) .and. len_trim(closure%digest) > 0) &
            text = new_line('a')//'compiler-includes:'//closure%digest
        if (len_trim(module_files) > 0) &
            text = text//new_line('a')//'source-directory-modules:'//module_files
    end function key_inputs_text

    subroutine compiler_include_chain(project_dir, tokens, memo, chain, known)
        !! The directories gfortran searches for `#include <x>` when it gets
        !! these command tokens, in its order: the include options, CPATH and
        !! its own directories; known is false for other compilers and when
        !! gfortran does not say. Serial code only; remembered per tokens in
        !! memo.
        character(len=*), intent(in) :: project_dir, tokens
        type(key_inputs_memo_t), intent(inout) :: memo
        character(len=512), allocatable, intent(out) :: chain(:)
        logical, intent(out) :: known
        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: packed, base_flags, text, line
        character(len=MAX_PATH) :: log_file
        integer :: i, n_args, exitcode, ierr, pos, line_end
        logical :: listing

        do i = 1, memo%n_chains
            if (memo%chain_tokens(i)%s /= tokens) cycle
            chain = memo%chains(i)%d
            known = .true.
            return
        end do
        known = .false.
        allocate (chain(0))
        dialect = compiler_dialect(fc_command())
        if (dialect%kind == COMPILER_GFORTRAN) then
            n_args = 0
            call append_fc_command(packed, n_args)
            call fc_base_flags_into(base_flags)
            call argv_push_split(packed, n_args, base_flags)
            call argv_push_split_nl(packed, n_args, tokens)
            call argv_push_split(packed, n_args, &
                '-cpp -E -v -x f95-cpp-input /dev/null -o /dev/null')
            call make_tmpfile('fo_include_chain', log_file)
            ! The list is found by its untranslated heading.
            call process_run_argv_logged(project_dir, packed, n_args, log_file, &
                .false., 30, exitcode, env_extra='LC_ALL=C')
            text = ''
            if (exitcode == 0) call read_text_file_alloc(trim(log_file), text, ierr)
            call delete_tmpfile(log_file)
            listing = .false.
            pos = 1
            do while (pos <= len(text))
                line_end = index(text(pos:), new_line('a'))
                if (line_end == 0) line_end = len(text) - pos + 2
                line = text(pos:pos + line_end - 2)
                pos = pos + line_end
                if (index(line, '#include <...>') == 1) then
                    listing = .true.
                    known = .true.
                else if (listing) then
                    if (len(line) < 2) exit
                    if (line(1:1) /= ' ') exit
                    i = index(line, ' (framework directory)')
                    if (i > 0) line = line(:i - 1)
                    chain = [chain, [character(len=512) :: line(2:)]]
                end if
            end do
        end if
        if (.not. known .or. memo%n_chains >= size(memo%chains)) return
        memo%n_chains = memo%n_chains + 1
        memo%chain_tokens(memo%n_chains)%s = tokens
        memo%chains(memo%n_chains)%d = chain
    end subroutine compiler_include_chain

    integer function native_jobs() result(jobs)
        character(len=32) :: value
        integer :: status, iostat

        jobs = process_detect_nproc()
        if (jobs < 1) jobs = 1
        call get_environment_variable('FO_JOBS', value, status=status)
        if (status /= 0 .or. len_trim(value) == 0) return
        read (value, *, iostat=iostat) jobs
        if (iostat /= 0 .or. jobs < 1) jobs = process_detect_nproc()
        if (jobs < 1) jobs = 1
    end function native_jobs

    subroutine gfortran_build(project_dir, log_file, exitcode, n_compiled, flags, &
            compiler_id, use_cache, up_to_date, tests_level, build_apps, apps_ready, &
            cached_test_dir)
        character(len=*), intent(in) :: project_dir, log_file
        integer, intent(out) :: exitcode
        integer, intent(out), optional :: n_compiled
        character(len=*), intent(in), optional :: flags
        character(len=*), intent(in), optional :: compiler_id
        logical, intent(in), optional :: use_cache
        logical, intent(out), optional :: up_to_date
        integer, intent(out), optional :: tests_level
        logical, intent(in), optional :: build_apps
        logical, intent(out), optional :: apps_ready
        character(len=*), intent(out), optional :: cached_test_dir

        type(fpm_config_t), allocatable :: config
        integer :: ierr, n_dep_includes, n_dep_objs, n_src_objs, nc
        character(len=512) :: mod_dir, obj_dir, bin_dir
        character(len=512), allocatable :: dep_includes(:)
        character(len=512), allocatable :: dep_objs(:)
        character(len=512), allocatable :: src_objs(:)
        logical, allocatable :: is_prog_arr(:)
        character(len=512) :: lf
        character(len=512) :: flag_text, compiler, request_flags, stamp_test_dir
        character(len=512) :: stamp_flags, stamp_request_flags
        character(len=512), allocatable :: stamp_roots(:)
        character(len=256) :: lock_message
        logical :: lock_ok, stamp_ok, stamp_hit, allow_cache
        integer :: stamp_tests_level
        logical :: want_apps, stamp_apps_ready
        integer :: n_stamp_roots

        lf = log_file
        if (present(up_to_date)) up_to_date = .false.
        if (present(tests_level)) tests_level = 0
        if (present(apps_ready)) apps_ready = .false.
        if (present(cached_test_dir)) cached_test_dir = ''
        if (len_trim(lf) == 0) lf = '/dev/null'
        call cache_set_file_hash_hook(memo_hash_file)
        flag_text = ''
        if (present(flags)) flag_text = flags
        request_flags = flag_text
        build_request_flags = request_flags
        stamp_request_flags = stamp_mode('')//request_key_flags(request_flags)
        if (present(compiler_id)) then
            compiler = compiler_id
        else
            call detect_compiler(compiler)
        end if
        allow_cache = .true.
        if (present(use_cache)) allow_cache = use_cache
        want_apps = .true.
        if (present(build_apps)) want_apps = build_apps
        stamp_hit = .false.
        if (allow_cache) then
            call build_stamp_quick_matches(project_dir, compiler, &
                stamp_request_flags, &
                stamp_hit, stamp_tests_level, stamp_apps_ready, stamp_test_dir)
            ! A tree built with flags for the CPU of its host, which the
            ! manifest may hold, is up to date only on such a host.
            if (.not. stamp_hit) call build_stamp_quick_matches(project_dir, &
                compiler, stamp_mode('=native')//request_key_flags(request_flags), &
                stamp_hit, stamp_tests_level, stamp_apps_ready, stamp_test_dir)
        end if
        if (stamp_hit .and. want_apps .and. .not. stamp_apps_ready) &
            stamp_hit = .false.
        if (stamp_hit) then
            if (present(n_compiled)) n_compiled = 0
            if (present(up_to_date)) up_to_date = .true.
            if (present(tests_level)) tests_level = stamp_tests_level
            if (present(apps_ready)) apps_ready = stamp_apps_ready
            if (present(cached_test_dir)) cached_test_dir = stamp_test_dir
            exitcode = 0
            return
        end if

        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) then
            write (error_unit, '(a)') 'fo: cannot read or validate fpm.toml in '// &
                trim(project_dir)
            exitcode = 1
            return
        end if
        ! Combine config flags with CLI flags
        call merge_flags(config, flag_text)
        call lock_check(project_dir, flag_text, lock_ok, lock_message)
        if (.not. lock_ok) then
            write (error_unit, '(a)') 'fo: '//trim(lock_message)
            exitcode = 1
            return
        end if
        call append_array_temporary_warning_flag(fc_command(), flag_text)

        mod_dir = trim(project_dir)//'/build/fo/mod'
        obj_dir = trim(project_dir)//'/build/fo/obj'
        bin_dir = native_output_dir(project_dir, request_flags, 'bin')
        ! The native tree is shared by every compiler, so a build with a
        ! different one would overwrite the modules, objects and binaries of
        ! the last. The .mod formats are incompatible, and worse, `fo exec`
        ! would then run a binary built by a compiler the caller did not ask
        ! for: a benchmark switching FO_FC measures the wrong lane and says
        ! nothing. Clear the tree when the compiler changes.
        call guard_compiler_switch(project_dir, mod_dir, obj_dir, bin_dir)
        call fs_make_dir(mod_dir)
        call fs_make_dir(obj_dir)
        call fs_make_dir(bin_dir)
        call native_record_profile(project_dir, request_flags)
        exitcode = 0
        if (exitcode /= 0) return

        call truncate_file(trim(lf))

        call guard_root_mod_shadow(project_dir, lf)

        ! request_flags, not flag_text: the CLI-resolved profile/optimization
        ! flags only, captured before merge_flags folds in this project's own
        ! [fortran] warning/error flags (e.g. -Warray-temporaries,
        ! -Werror=implicit-interface). Those are this project's policy, not
        ! a third-party dependency's, and appending them to a git dependency
        ! build can turn warnings already present in vendored code into
        ! build noise (or, with -Werror flags, failures) that has nothing to
        ! do with the optimization-level bug this is fixing.
        call validate_native_deps(project_dir, exitcode)
        if (exitcode /= 0) return
        call merge_dep_link_libs(project_dir, config)
        ! Acquired dependency manifests can add an OpenMP runtime requirement.
        flag_text = request_flags
        call merge_flags(config, flag_text)
        call append_array_temporary_warning_flag(fc_command(), flag_text)

        call find_dep_artifacts(project_dir, config, dep_includes, n_dep_includes, &
            dep_objs, n_dep_objs, .true.)
        stamp_request_flags = stamp_mode(compile_key_flags(flag_text))// &
            request_key_flags(request_flags)
        stamp_flags = stamp_mode(compile_key_flags(flag_text))// &
            compile_key_flags(flag_text)
        call collect_stamp_roots(project_dir, stamp_roots, n_stamp_roots, stamp_ok)
        stamp_hit = .false.
        if (allow_cache .and. stamp_ok) then
            call build_stamp_matches(project_dir, compiler, stamp_flags, stamp_roots, &
                n_stamp_roots, stamp_hit, stamp_tests_level, stamp_apps_ready, &
                stamp_test_dir)
        end if
        if (stamp_hit .and. want_apps .and. .not. stamp_apps_ready) &
            stamp_hit = .false.
        if (stamp_hit) then
            if (present(n_compiled)) n_compiled = 0
            if (present(up_to_date)) up_to_date = .true.
            if (present(tests_level)) tests_level = stamp_tests_level
            if (present(apps_ready)) apps_ready = stamp_apps_ready
            if (present(cached_test_dir)) cached_test_dir = stamp_test_dir
            exitcode = 0
            return
        end if

        nc = 0
        call compile_sources(project_dir, config%source_dir, config%app_dir, &
            config%example_dir, config%auto_examples .or. config%n_examples > 0, &
            mod_dir, obj_dir, dep_includes, n_dep_includes, dep_objs, n_dep_objs, lf, &
            src_objs, n_src_objs, is_prog_arr, exitcode, nc, &
            flag_text, compiler, want_apps, config, use_cache)
        if (exitcode /= 0) then
            call archive_abandon(pending_archive)
            return
        end if

        if (present(n_compiled)) n_compiled = nc

        if (want_apps) then
            call link_app_binaries(project_dir, config, bin_dir, &
                native_output_dir(project_dir, request_flags, 'app'), src_objs, &
                n_src_objs, is_prog_arr, dep_objs, n_dep_objs, lf, exitcode, &
                flags=flag_text, use_cache=use_cache)
        end if
        if (exitcode == 0 .and. allow_cache .and. stamp_ok) then
            call build_stamp_save(project_dir, compiler, stamp_flags, &
                stamp_request_flags, stamp_roots, n_stamp_roots, 0, want_apps, &
                config%test_dir)
        end if
        if (present(apps_ready)) apps_ready = want_apps
        if (present(cached_test_dir)) cached_test_dir = config%test_dir
        call settle_pending_archive(exitcode == 0)
        call memo_save()
    end subroutine gfortran_build

    subroutine settle_pending_archive(keep)
        !! A started archive nobody collected is published (keep) or dropped,
        !! so no ar or staging directory outlives the build.
        logical, intent(in) :: keep
        character(len=1024) :: archive_path
        integer :: exitcode

        if (.not. pending_archive%started) return
        if (keep) then
            call archive_finish(pending_archive, '', archive_path, exitcode)
        else
            call archive_abandon(pending_archive)
        end if
    end subroutine settle_pending_archive

    subroutine validate_native_deps(project_dir, exitcode)
        character(len=*), intent(in) :: project_dir
        integer, intent(out) :: exitcode
        type(resolved_src_t), allocatable :: deps(:)
        integer :: n_deps, n_unresolved

        call dep_acquire_sources(project_dir, exitcode)
        if (exitcode /= 0) return
        call resolve_dep_srcs(project_dir, deps, n_deps, n_unresolved, exitcode)
        if (exitcode /= 0) return
        if (n_unresolved > 0) then
            write (error_unit, '(a)') 'fo: native dependency sources remain unresolved'
            exitcode = 1
            return
        end if
        call resolve_dev_dep_srcs(project_dir, deps, n_deps, exitcode)
    end subroutine validate_native_deps

    subroutine guard_compiler_switch(project_dir, mod_dir, obj_dir, bin_dir)
        !! Record which compiler owns the native build tree and wipe it when
        !! that changes.
        use fo_fs, only: fs_remove_tree, fs_write_text
        character(len=*), intent(in) :: project_dir, mod_dir, obj_dir, bin_dir

        character(len=512) :: stamp_path, recorded, current
        integer :: unit, iostat

        current = trim(fc_command())
        stamp_path = trim(project_dir)//'/build/fo/compiler'
        recorded = ''
        open (newunit=unit, file=trim(stamp_path), status='old', &
            action='read', iostat=iostat)
        if (iostat == 0) then
            read (unit, '(a)', iostat=iostat) recorded
            close (unit)
        end if

        if (len_trim(recorded) > 0 .and. trim(recorded) /= trim(current)) then
            write (error_unit, '(a)') 'fo: compiler changed from '// &
                trim(recorded)//' to '//trim(current)//'; rebuilding'
            call fs_remove_tree(trim(mod_dir))
            call fs_remove_tree(trim(obj_dir))
            call fs_remove_tree(trim(bin_dir))
            call fs_remove_tree(trim(project_dir)//'/build/fo/bin')
            call fs_remove_tree(trim(project_dir)//'/build/fo/app')
            call fs_remove_tree(native_profiles_dir(project_dir))
        end if
        call fs_make_dir(trim(project_dir)//'/build/fo')
        call fs_write_text(trim(stamp_path), trim(current)//new_line('a'))
    end subroutine guard_compiler_switch

    subroutine guard_root_mod_shadow(project_dir, log_file)
        !! Stale root module and object files silently shadow
        !! build/fo/mod: gfortran searches the compile working directory before
        !! the -I include dirs, so a leftover root module pins an old interface
        !! and a fresh source change appears as "symbol not found". Editors such
        !! as VS Code Modern Fortran write modules to the project root by
        !! default. Remove them up front and tell the user why, on stderr and in
        !! the build log.
        character(len=*), intent(in) :: project_dir, log_file
        character(len=200) :: line1, line2
        integer :: n_removed, u, ios

        call clean_root_build_artifacts(project_dir, n_removed)
        if (n_removed == 0) return

        write (line1, '(a,i0,a)') 'fo: removed ', n_removed, &
            ' stale root .mod, .smod, and .o build artifact(s)'
        line2 = 'fo: they shadow build/fo/mod and pin stale module interfaces; '// &
            'point your editor''s module output outside the project root '// &
            '(VS Code Modern Fortran: fortran.linter.modOutput)'
        write (error_unit, '(a)') trim(line1)
        write (error_unit, '(a)') trim(line2)
        if (len_trim(log_file) == 0) return
        open (newunit=u, file=trim(log_file), status='unknown', position='append', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') trim(line1)
        write (u, '(a)') trim(line2)
        close (u)
    end subroutine guard_root_mod_shadow

    subroutine gfortran_test(project_dir, log_file, exitcode, include_slow, &
            n_compiled, flags, use_cache, names, n_names)
        !! Build the test binaries of a project. An absent or empty name list
        !! selects every test; running them is gfortran_run_tests.
        character(len=*), intent(in) :: project_dir, log_file
        integer, intent(out) :: exitcode
        logical, intent(in), optional :: include_slow
        integer, intent(out), optional :: n_compiled
        character(len=*), intent(in), optional :: flags
        logical, intent(in), optional :: use_cache
        character(len=*), intent(in), optional :: names(:)
        integer, intent(in), optional :: n_names

        type(fpm_config_t), allocatable :: config
        integer :: ierr, n_dep_includes, n_dep_objs, n_lib_objs, n_sel
        character(len=512) :: mod_dir, obj_dir, bin_dir
        character(len=512), allocatable :: dep_includes(:)
        character(len=512), allocatable :: dep_objs(:)
        character(len=512), allocatable :: lib_objs(:)
        character(len=512) :: lf, flag_text, request_flags, test_dir
        character(len=128) :: no_names(1)
        logical :: slow, build_current, tests_current, apps_current
        logical :: target_outputs_ready
        integer :: tests_level, saved_level
        character(len=:), allocatable :: prepared

        lf = log_file
        if (len_trim(lf) == 0) lf = '/dev/null'
        slow = .false.
        if (present(include_slow)) slow = include_slow
        flag_text = ''
        if (present(flags)) flag_text = flags
        request_flags = flag_text
        no_names = ''
        n_sel = 0
        if (present(names) .and. present(n_names)) n_sel = n_names
        if (present(n_compiled)) n_compiled = 0

        ! Tests may run the project's apps, so they are built from the current
        ! sources too. When only the apps do not build, their old binaries are
        ! removed and the tests that do not need them still run.
        call gfortran_build(project_dir, lf, exitcode, flags=flag_text, &
            use_cache=use_cache, up_to_date=build_current, &
            tests_level=tests_level, &
            build_apps=.true., apps_ready=apps_current, cached_test_dir=test_dir)
        if (exitcode /= 0) then
            call gfortran_build(project_dir, lf, exitcode, flags=flag_text, &
                use_cache=use_cache, up_to_date=build_current, &
                tests_level=tests_level, &
                build_apps=.false., apps_ready=apps_current, cached_test_dir=test_dir)
            if (exitcode /= 0) return
            call remove_stale_apps(project_dir, request_flags)
            apps_current = .false.
        end if

        ! A run without slow tests needs only the non-slow ones prepared, and
        ! named tests only themselves.
        tests_current = tests_level == 2 .or. (tests_level == 1 .and. .not. slow)
        prepared = ''
        if (build_current) call build_stamp_prepared(project_dir, prepared)
        if (build_current .and. .not. tests_current .and. n_sel > 0) &
            tests_current = all_listed(names(1:n_sel), prepared)
        bin_dir = native_output_dir(project_dir, request_flags, 'bin')
        if (build_current .and. tests_current) then
            if (n_sel > 0) then
                call selected_test_targets_ready(project_dir, test_dir, bin_dir, &
                    names, n_sel, slow, target_outputs_ready)
            else
                call selected_test_targets_ready(project_dir, test_dir, bin_dir, &
                    no_names, 0, slow, target_outputs_ready)
            end if
            if (.not. target_outputs_ready) tests_current = .false.
        end if
        if (build_current .and. tests_current) return

        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) then
            exitcode = 1
            return
        end if
        call merge_dep_link_libs(project_dir, config)
        call merge_flags(config, flag_text)

        mod_dir = trim(project_dir)//'/build/fo/mod'
        obj_dir = trim(project_dir)//'/build/fo/obj'

        call find_dep_artifacts(project_dir, config, dep_includes, n_dep_includes, &
            dep_objs, n_dep_objs, .true.)
        call collect_current_lib_objs(project_dir, config, obj_dir, dep_includes, &
            n_dep_includes, dep_objs, n_dep_objs, lib_objs, n_lib_objs)

        if (n_sel > 0) then
            call compile_tests(project_dir, config%test_dir, mod_dir, obj_dir, &
                bin_dir, dep_includes, n_dep_includes, &
                dep_objs, n_dep_objs, lib_objs, n_lib_objs, &
                config%link_libs, config%n_link_libs, lf, &
                names, n_sel, slow, exitcode, n_compiled, &
                flags=flag_text, use_cache=use_cache)
        else
            call compile_tests(project_dir, config%test_dir, mod_dir, obj_dir, &
                bin_dir, dep_includes, n_dep_includes, &
                dep_objs, n_dep_objs, lib_objs, n_lib_objs, &
                config%link_libs, config%n_link_libs, lf, &
                no_names, 0, slow, exitcode, n_compiled, &
                flags=flag_text, use_cache=use_cache)
        end if
        ! Unchanged inputs keep what was prepared before; changed ones start
        ! from what this run prepared.
        saved_level = prepared_tests_level(n_sel, slow)
        if (build_current) then
            saved_level = max(saved_level, tests_level)
        else
            prepared = ''
        end if
        if (n_sel > 0) prepared = prepared//new_names(names(1:n_sel), prepared)
        if (exitcode == 0) call refresh_build_stamp(project_dir, flag_text, &
            request_flags, saved_level, apps_current, &
            config%test_dir, use_cache, prepared)
        call memo_save()
    end subroutine gfortran_test

    subroutine remove_stale_apps(project_dir, request_flags)
        !! The apps do not build: their binaries from an earlier build are
        !! removed, so no test runs an app older than its sources.
        character(len=*), intent(in) :: project_dir, request_flags
        character(len=:), allocatable :: app_dir, bin_dir
        character(len=MAX_PATH), allocatable :: stale(:)
        integer :: n_stale, i, slash

        app_dir = native_output_dir(project_dir, request_flags, 'app')
        bin_dir = native_output_dir(project_dir, request_flags, 'bin')
        call fs_collect_files(app_dir, '', '', '', stale, n_stale, recursive=.false.)
        do i = 1, n_stale
            slash = index(stale(i), '/', back=.true.)
            call fs_remove_file(bin_dir//'/'//trim(stale(i)(slash + 1:)))
            call fs_remove_file(trim(stale(i)))
        end do
        write (error_unit, '(a)') 'fo: warning: the apps do not build; their old '// &
            'binaries were removed and tests that run them fail (see the build log)'
    end subroutine remove_stale_apps

    subroutine gfortran_run_tests(project_dir, log_file, exitcode, include_slow, &
            names, n_names, flags)
        !! Run already-built tests from the tree of the given requested flags.
        character(len=*), intent(in) :: project_dir, log_file
        integer, intent(out) :: exitcode
        logical, intent(in) :: include_slow
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: n_names
        character(len=*), intent(in), optional :: flags

        type(fpm_config_t), allocatable :: config
        character(len=512) :: bin_dir, lf, request_flags
        integer :: ierr

        exitcode = 1
        if (n_names < 0 .or. n_names > size(names)) return
        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) return
        lf = log_file
        if (len_trim(lf) == 0) lf = '/dev/null'
        request_flags = ''
        if (present(flags)) request_flags = flags
        bin_dir = native_output_dir(project_dir, request_flags, 'bin')
        call run_current_tests(project_dir, config%test_dir, bin_dir, names, &
            n_names, include_slow, lf, exitcode)
    end subroutine gfortran_run_tests

    subroutine append_link_library_roots(project_dir, roots, n_roots, ok)
        !! The external libraries that link entries resolve to (liric.a found
        !! through LIBRARY_PATH, say) are build inputs: a rebuilt library must
        !! invalidate the build stamp, or the executables are not relinked.
        character(len=*), intent(in) :: project_dir
        character(len=*), allocatable, intent(inout) :: roots(:)
        integer, intent(inout) :: n_roots
        logical, intent(inout) :: ok
        type(fpm_config_t), allocatable :: config
        character(len=512), allocatable :: dirs(:)
        character(len=1024) :: token
        integer :: n_dirs, n_env, i, ierr
        logical :: exists

        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) then
            ok = .false.
            return
        end if
        call merge_dep_link_libs(project_dir, config)
        call build_lib_search_dirs(dirs, n_dirs, n_env)
        do i = 1, config%n_link_libs
            call resolve_link_token(project_dir, trim(config%link_libs(i)), dirs, &
                n_dirs, n_env, token)
            inquire (file=trim(token), exist=exists)
            if (.not. exists) cycle
            n_roots = n_roots + 1
            call reserve(roots, n_roots)
            roots(n_roots) = trim(token)
        end do
    end subroutine append_link_library_roots

    subroutine collect_stamp_roots(project_dir, roots, n_roots, ok)
        character(len=*), intent(in) :: project_dir
        character(len=*), allocatable, intent(inout) :: roots(:)
        integer, intent(out) :: n_roots
        logical, intent(out) :: ok

        type(resolved_src_t), allocatable :: deps(:), devs(:)
        integer :: n_deps, n_dev, n_unresolved, ierr, i, j, slash
        character(len=512) :: registry_config

        call reserve(roots, 0)
        call resolve_dep_srcs(project_dir, deps, n_deps, n_unresolved, ierr)
        ok = ierr == 0 .and. n_unresolved == 0
        n_roots = 0
        if (.not. ok) return
        do i = 1, n_deps
            n_roots = n_roots + 1
            call reserve(roots, n_roots)
            roots(n_roots) = deps(i)%dir
            if (deps(i)%kind /= DEP_REGISTRY) cycle
            if (index(trim(deps(i)%dir), trim(project_dir)// &
                '/build/dependencies/') == 1) cycle
            call reserve(roots, n_roots + 2)
            if (deps(i)%registry_latest) then
                slash = index(trim(deps(i)%dir), '/', back=.true.)
                n_roots = n_roots + 1
                roots(n_roots) = deps(i)%dir(:slash - 1)
            end if
            call registry_config_path(registry_config, ierr)
            if (ierr /= 0) then
                ok = .false.
                return
            end if
            n_roots = n_roots + 1
            roots(n_roots) = trim(registry_config)
        end do
        call resolve_dev_dep_srcs(project_dir, devs, n_dev, ierr)
        if (ierr /= 0) then
            ok = .false.
            return
        end if
        do i = 1, n_dev
            do j = 1, n_roots
                if (trim(roots(j)) == trim(devs(i)%dir)) exit
            end do
            if (j <= n_roots) cycle
            n_roots = n_roots + 1
            call reserve(roots, n_roots)
            roots(n_roots) = devs(i)%dir
            if (devs(i)%kind /= DEP_REGISTRY) cycle
            if (index(trim(devs(i)%dir), trim(project_dir)// &
                '/build/dependencies/') == 1) cycle
            call reserve(roots, n_roots + 2)
            if (devs(i)%registry_latest) then
                slash = index(trim(devs(i)%dir), '/', back=.true.)
                n_roots = n_roots + 1
                roots(n_roots) = devs(i)%dir(:slash - 1)
            end if
            call registry_config_path(registry_config, ierr)
            if (ierr /= 0) then
                ok = .false.
                return
            end if
            n_roots = n_roots + 1
            roots(n_roots) = trim(registry_config)
        end do
        call append_link_library_roots(project_dir, roots, n_roots, ok)
    end subroutine collect_stamp_roots

    integer function prepared_tests_level(n_selected, slow) result(level)
        !! Only a complete preparation certifies every executable of a set;
        !! named subsets leave other images to their own action checks.
        integer, intent(in) :: n_selected
        logical, intent(in) :: slow

        level = 0
        if (n_selected > 0) return
        level = 1
        if (slow) level = 2
    end function prepared_tests_level

    logical function all_listed(names, list) result(found)
        !! Every name is a line of list.
        character(len=*), intent(in) :: names(:), list
        integer :: i

        found = .true.
        do i = 1, size(names)
            if (index(achar(10)//list, achar(10)//trim(names(i))//achar(10)) == 0) then
                found = .false.
                return
            end if
        end do
    end function all_listed

    function new_names(names, list) result(text)
        !! The lines for the names not yet in list or earlier in names.
        character(len=*), intent(in) :: names(:), list
        character(len=:), allocatable :: text
        integer :: i

        text = ''
        do i = 1, size(names)
            if (all_listed(names(i:i), list//text)) cycle
            text = text//trim(names(i))//achar(10)
        end do
    end function new_names

    subroutine refresh_build_stamp(project_dir, flags, request_flags, tests_level, &
            apps_ready, test_dir, use_cache, prepared)
        character(len=*), intent(in) :: project_dir, flags, request_flags
        integer, intent(in) :: tests_level
        logical, intent(in) :: apps_ready
        character(len=*), intent(in) :: test_dir
        logical, intent(in), optional :: use_cache
        character(len=*), intent(in), optional :: prepared

        character(len=512) :: compiler, stamp_flags, stamp_request_flags
        character(len=512), allocatable :: roots(:)
        integer :: n_roots
        logical :: ok, allow_cache

        allow_cache = .true.
        if (present(use_cache)) allow_cache = use_cache
        if (.not. allow_cache) return
        call collect_stamp_roots(project_dir, roots, n_roots, ok)
        if (.not. ok) return
        stamp_flags = flags
        call append_array_temporary_warning_flag(fc_command(), stamp_flags)
        stamp_request_flags = stamp_mode(compile_key_flags(stamp_flags))// &
            request_key_flags(request_flags)
        stamp_flags = stamp_mode(compile_key_flags(stamp_flags))// &
            compile_key_flags(stamp_flags)
        call detect_compiler(compiler)
        call build_stamp_save(project_dir, compiler, stamp_flags, &
            stamp_request_flags, roots, n_roots, tests_level, apps_ready, test_dir, &
            prepared)
    end subroutine refresh_build_stamp

    integer function dispatcher_node(filenames, is_prog, topo_order, n_order, &
            config, test_dir) &
            result(node)
        !! The DAG node that builds the consolidated dispatcher program, found
        !! by its public manifest name. 0 when a project declares a dispatcher it
        !! does not ship: marked modules then have no runnable target, while
        !! programs can still run through their own node.
        character(len=*), intent(in) :: filenames(:), test_dir
        logical, intent(in) :: is_prog(:)
        type(fpm_config_t), intent(in) :: config
        integer, intent(in) :: topo_order(:), n_order
        character(len=256) :: base
        integer :: i

        node = 0
        do i = 1, n_order
            if (len_trim(filenames(topo_order(i))) == 0) cycle
            if (.not. is_prog(topo_order(i))) cycle
            base = gfortran_test_source_name(config, test_dir, &
                filenames(topo_order(i)))
            if (trim(base) == trim(config%dispatcher)) then
                node = topo_order(i)
                return
            end if
        end do
    end function dispatcher_node

    subroutine run_current_tests(project_dir, test_dir, bin_dir, selected_names, &
            n_selected, include_slow, log_file, exitcode)
        !! Run the tests the current flag profile already built, and report each
        !! by name. Independent executables run as a team (suite wall used to be
        !! the sum of ~500 serial 20ms runs while 30 cores sat idle); results
        !! still report in scan order, so the fail-name set is run-width
        !! independent.
        character(len=*), intent(in) :: project_dir, test_dir, bin_dir, log_file
        character(len=*), intent(in) :: selected_names(:)
        integer, intent(in) :: n_selected
        logical, intent(in) :: include_slow
        integer, intent(out) :: exitcode

        type(scan_unit_t), allocatable :: units(:)
        type(fpm_config_t), allocatable :: config
        type(current_test_t), allocatable :: tests(:)
        integer :: n_units, n_tests, ierr, warn_s, i, log_unit, ios
        character(len=MAX_PATH) :: execution_cwd
        integer(8) :: wall0, wall1, wall_rate
        real :: wall_secs

        exitcode = 0
        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) then
            exitcode = 1
            return
        end if
        call scan_project_test_units(project_dir, config, units, n_units, ierr, &
            use_cached=.true.)
        if (ierr /= 0) then
            exitcode = 1
            return
        end if
        warn_s = test_warn_seconds(test_timeout_seconds(config))
        call select_current_tests(project_dir, config, units, n_units, test_dir, &
            bin_dir, selected_names, n_selected, include_slow, tests, n_tests)
        execution_cwd = test_execution_cwd(project_dir)
        if (len_trim(execution_cwd) == 0) then
            exitcode = 1
            return
        end if
        call prepare_test_app_outputs(project_dir, execution_cwd, bin_dir, exitcode)
        if (exitcode /= 0) return
        ! The report appends to the log; a build that had nothing to do left none.
        open (newunit=log_unit, file=trim(log_file), position='append', &
            status='unknown', iostat=ios)
        if (ios == 0) close (log_unit)
        call prepare_current_cases(execution_cwd, config, selected_names, &
            n_selected, tests, n_tests)
        call system_clock(wall0, wall_rate)
        call run_current_team(project_dir, execution_cwd, config, tests, n_tests)
        call system_clock(wall1)
        wall_secs = 0.0
        if (wall_rate > 0) wall_secs = real(wall1 - wall0) / real(wall_rate)
        call report_current_tests(project_dir, log_file, tests, n_tests, warn_s, &
            exitcode, wall_secs)
        do i = 1, n_tests
            if (allocated(tests(i)%args)) deallocate (tests(i)%args)
        end do
    end subroutine run_current_tests

    subroutine prepare_test_app_outputs(project_dir, execution_cwd, bin_dir, ierr)
        character(len=*), intent(in) :: project_dir, execution_cwd, bin_dir
        integer, intent(out) :: ierr

        character(len=MAX_PATH) :: message, app_output_dir
        integer :: bin_marker

        ierr = 0
        if (trim(execution_cwd) == trim(project_dir)) return
        message = ''
        app_output_dir = bin_dir
        bin_marker = len_trim(app_output_dir) - 3
        if (bin_marker < 1) then
            ierr = 1
        else if (app_output_dir(bin_marker:bin_marker + 3) /= '/bin') then
            ierr = 1
        else
            app_output_dir(bin_marker + 1:bin_marker + 3) = 'app'
            call execution_view_copy_app_outputs(project_dir, execution_cwd, &
                trim(app_output_dir), bin_dir, ierr, message)
        end if
        if (ierr /= 0) then
            if (len_trim(message) == 0) &
                message = 'cannot resolve profile app output directory'
            write (error_unit, '(a)') 'fo: '//trim(message)
        end if
    end subroutine prepare_test_app_outputs

    function test_execution_cwd(project_dir) result(execution_cwd)
        character(len=*), intent(in) :: project_dir
        character(len=MAX_PATH) :: execution_cwd, requested_execution_cwd
        type(status_t) :: unset
        integer :: cwd_status

        execution_cwd = project_dir
        requested_execution_cwd = ''
        call get_environment_variable('FO_GREMLIN_EXECUTION_CWD', &
            requested_execution_cwd, status=cwd_status)
        if (cwd_status == 0 .and. len_trim(requested_execution_cwd) > 0) then
            ! Consume this CLI payload's private routing hint after selecting
            ! its cwd; nested Fo commands then use their own project cwd.
            call system_set_variable('FO_GREMLIN_EXECUTION_CWD', status=unset)
            if (.not. unset%ok()) then
                write (error_unit, '(a)') &
                    'fo: cannot clear internal Gremlin execution cwd from test environment'
                execution_cwd = ''
            else
                execution_cwd = trim(requested_execution_cwd)
            end if
        end if
    end function test_execution_cwd

    subroutine selected_test_targets_ready(project_dir, test_dir, bin_dir, &
            selected_names, n_selected, include_slow, ready)
        !! A build stamp records that test outputs were once produced, but a
        !! targeted build may have materialized only part of the suite. Before
        !! taking the stamped fast path, confirm every selected executable is
        !! still present (including dispatcher-routed targets).
        character(len=*), intent(in) :: project_dir, test_dir, bin_dir
        character(len=*), intent(in) :: selected_names(:)
        integer, intent(in) :: n_selected
        logical, intent(in) :: include_slow
        logical, intent(out) :: ready

        type(scan_unit_t), allocatable :: units(:)
        type(fpm_config_t), allocatable :: config
        type(current_test_t), allocatable :: tests(:)
        integer :: n_units, n_tests, ierr, i
        logical :: exists

        ready = .false.
        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) return
        call scan_project_test_units(project_dir, config, units, n_units, ierr, &
            use_cached=.true.)
        if (ierr /= 0) return
        call select_current_tests(project_dir, config, units, n_units, test_dir, &
            bin_dir, selected_names, n_selected, include_slow, tests, n_tests)
        ready = .true.
        do i = 1, n_tests
            inquire (file=trim(tests(i)%bin), exist=exists)
            if (.not. exists) ready = .false.
            call delete_tmpfile(tests(i)%log)
            if (allocated(tests(i)%args)) deallocate (tests(i)%args)
        end do
    end subroutine selected_test_targets_ready

    logical function unit_has_dispatcher_marker(unit, project_dir, test_dir) &
            result(has)
        !! Whether a scanned test unit opts into the dispatcher. The scanned
        !! `filename` is already openable as it stands (`scan_file` opens it
        !! directly), so joining it onto `project_dir/test_dir/` doubles the
        !! path and silently misses the marker - which reads as "routing does
        !! not fire" while every piece looks correctly wired. Try the scanned
        !! path first, then the joined one, so the marker is found whichever
        !! form the scanner handed back.
        type(scan_unit_t), intent(in) :: unit
        character(len=*), intent(in) :: project_dir, test_dir

        has = source_has_marker(trim(unit%filename), '! fo: dispatcher')
        if (has) return
        has = source_has_marker(trim(project_dir)//'/'//trim(test_dir)//'/'// &
            trim(unit%filename), '! fo: dispatcher')
    end function unit_has_dispatcher_marker

    logical function test_source_eligible(filename, is_program, has_dispatcher, &
            has_node) result(eligible)
        !! Runnable sources need a build unit; marked modules also need a
        !! real dispatcher program.
        character(len=*), intent(in) :: filename
        logical, intent(in) :: is_program, has_dispatcher, has_node

        eligible = .false.
        if (.not. has_node) return
        eligible = .true.
        if (is_program) return
        eligible = .false.
        if (.not. has_dispatcher) return
        eligible = source_has_marker(filename, '! fo: dispatcher')
    end function test_source_eligible

    logical function scanned_dispatcher_available(config, test_dir, units, &
            n_units) result(available)
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: test_dir
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        character(len=MAX_PATH) :: name
        integer :: i

        available = .false.
        if (len_trim(config%dispatcher) == 0) return
        do i = 1, n_units
            if (.not. units(i)%is_program) cycle
            name = gfortran_test_source_name(config, test_dir, units(i)%filename)
            if (len_trim(name) == 0) cycle
            if (trim(name) /= trim(config%dispatcher)) cycle
            available = .true.
            return
        end do
    end function scanned_dispatcher_available

    subroutine dispatch_target(bin_dir, dispatcher, name, bin, args)
        !! Where a marked test actually runs: inside the consolidated binary,
        !! with its own name as argv, instead of linking a fresh copy of the
        !! library. The dispatcher itself never dispatches to itself - that
        !! recursion has no base case and shows up as a hung suite.
        character(len=*), intent(in) :: bin_dir, dispatcher, name
        character(len=*), intent(out) :: bin
        character(len=:), allocatable, intent(out) :: args
        character(len=:), allocatable :: args_

        if (name == trim(dispatcher)) then
            bin = trim(bin_dir)//'/'//trim(name)
            return
        end if
        bin = trim(bin_dir)//'/'//trim(dispatcher)
        allocate (character(len=len_trim(name)) :: args_)
        args_ = trim(name)
        call move_alloc(args_, args)
    end subroutine dispatch_target

    logical function source_has_marker(path, marker) result(has)
        !! Whether a test source carries the dispatcher marker. Explicit per
        !! file, so the conversion is visible in `git diff` and a test that
        !! needs its own executable (shell-driven parity oracle, corpus
        !! walker) simply never gets the marker.
        character(len=*), intent(in) :: path, marker
        character(len=4096) :: line
        integer :: u, ios

        has = .false.
        open (newunit=u, file=trim(path), action='read', status='old', iostat=ios)
        if (ios /= 0) return
        do
            read (u, '(a)', iostat=ios) line
            if (ios /= 0) exit
            if (line(:len(marker)) == marker) then
                has = .true.
                exit
            end if
        end do
        close (u)
    end function source_has_marker

    subroutine gfortran_selected_test_names(project_dir, filenames, node_ids, &
            n_ids, include_slow, names, n_names, selected_node_ids)
        !! Selection uses source identities, not DAG module labels. Marked
        !! module-only cases keep their filenames as public names; ordinary
        !! helper modules and the dispatcher's infrastructure are excluded.
        character(len=*), intent(in) :: project_dir, filenames(:)
        integer, intent(in) :: node_ids(:), n_ids
        logical, intent(in) :: include_slow
        character(len=*), intent(out) :: names(:)
        integer, intent(out) :: n_names
        integer, intent(out), optional :: selected_node_ids(:)

        type(fpm_config_t), allocatable :: config
        type(scan_unit_t), allocatable :: units(:)
        character(len=MAX_PATH) :: name
        integer :: i, j, n_units, ierr
        logical :: has_dispatcher

        names = ''
        n_names = 0
        if (present(selected_node_ids)) selected_node_ids = 0
        call fpm_config_allocate(config)
        call fpm_config_parse(project_dir, config, ierr)
        if (ierr /= 0) return
        call scan_project_test_units(project_dir, config, units, n_units, ierr)
        if (ierr /= 0) return
        has_dispatcher = scanned_dispatcher_available(config, config%test_dir, &
            units, n_units)
        do i = 1, n_units
            if (.not. test_source_eligible(units(i)%filename, &
                units(i)%is_program, has_dispatcher, &
                units(i)%is_program .or. len_trim(units(i)%module_name) > 0)) cycle
            do j = 1, n_ids
                if (trim(filenames(node_ids(j))) == trim(units(i)%filename)) exit
            end do
            if (j > n_ids) cycle
            name = gfortran_test_source_name(config, config%test_dir, &
                units(i)%filename)
            if (len_trim(name) == 0) cycle
            if (trim(name) == trim(config%dispatcher)) cycle
            if (.not. include_slow .and. is_slow_test(name)) cycle
            if (selected_test(name, names, n_names)) cycle
            if (n_names >= size(names)) exit
            if (present(selected_node_ids)) then
                if (n_names >= size(selected_node_ids)) exit
            end if
            n_names = n_names + 1
            names(n_names) = name
            if (present(selected_node_ids)) &
                selected_node_ids(n_names) = node_ids(j)
        end do
    end subroutine gfortran_selected_test_names

    subroutine select_current_tests(project_dir, config, units, n_units, &
            test_dir, bin_dir, selected_names, n_selected, include_slow, &
            tests, n_tests)
        !! The tests to run: programs of this profile, minus slow unless asked,
        !! intersected with an explicit selection; each gets its own log path.
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units, n_selected
        character(len=*), intent(in) :: test_dir, bin_dir, selected_names(:)
        logical, intent(in) :: include_slow
        type(current_test_t), allocatable, intent(out) :: tests(:)
        integer, intent(out) :: n_tests

        character(len=MAX_PATH) :: name
        integer :: i
        logical :: has_dispatcher

        has_dispatcher = scanned_dispatcher_available(config, test_dir, units, &
            n_units)
        allocate (tests(max(1, n_units)))
        n_tests = 0
        do i = 1, n_units
            if (.not. test_source_eligible(units(i)%filename, &
                units(i)%is_program, has_dispatcher, &
                units(i)%is_program .or. len_trim(units(i)%module_name) > 0)) cycle
            name = gfortran_test_source_name(config, test_dir, units(i)%filename)
            if (len_trim(name) == 0) cycle
            ! The dispatcher is infrastructure, not a test: scanned as one it
            ! gets run bare and fails its own usage check, which would read as
            ! a suite regression. It still builds, because routed tests link it
            ! through their own node, and `fo test <dispatcher>` by explicit
            ! request reaches it below this line.
            if (len_trim(config%dispatcher) > 0 .and. &
                trim(name) == trim(config%dispatcher) .and. &
                .not. selected_test(name, selected_names, n_selected)) cycle
            if (.not. include_slow .and. is_slow_test(name)) cycle
            if (n_selected > 0) then
                if (.not. selected_test(name, selected_names, n_selected)) cycle
            end if
            n_tests = n_tests + 1
            tests(n_tests)%name = name
            tests(n_tests)%source = units(i)%filename
            tests(n_tests)%bin = trim(bin_dir)//'/'//trim(name)
            tests(n_tests)%args = manifest_test_args(config, name)
            if (has_dispatcher .and. &
                unit_has_dispatcher_marker(units(i), project_dir, test_dir) &
                ) then
                call dispatch_target(bin_dir, config%dispatcher, name, &
                    tests(n_tests)%bin, tests(n_tests)%args)
            end if
            call make_tmpfile('fo_test_case', tests(n_tests)%log)
        end do
    end subroutine select_current_tests

    subroutine prepare_current_cases(execution_cwd, config, selected_names, &
            n_selected, tests, n_tests)
        !! Retry and SLOW policy of every selected test, then each executable
        !! that lists its cases (fo_test_cases) becomes one test per case,
        !! `exe::case`, filtered by the `exe::glob` names selected. An
        !! executable run with arguments, or without a listing, stays one test.
        !! A filter that cannot be applied is a failed test with the reason.
        character(len=*), intent(in) :: execution_cwd, selected_names(:)
        type(fpm_config_t), intent(in) :: config
        integer, intent(in) :: n_selected
        type(current_test_t), allocatable, intent(inout) :: tests(:)
        integer, intent(inout) :: n_tests

        type(current_test_t), allocatable :: out(:)
        type(case_listing_t) :: listing
        character(len=:), allocatable :: filter, args, env
        integer :: i, k, n
        logical :: any_case

        allocate (out(max(1, n_tests)))
        n = 0
        do i = 1, n_tests
            call test_policy(config, trim(tests(i)%name), trim(tests(i)%source), &
                tests(i)%retries, tests(i)%slow_period, tests(i)%slow_after)
            filter = selected_filter(tests(i)%name, selected_names, n_selected)
            if (len_trim(tests(i)%args) > 0) then
                if (len(filter) > 0) then
                    call fail_test(tests(i), 'cannot select cases of '// &
                        trim(tests(i)%name)//': it runs with arguments')
                end if
                call append_test(tests(i))
                cycle
            end if
            call case_list(trim(tests(i)%bin), execution_cwd, listing)
            if (size(listing%names) == 0) then
                if (len(filter) > 0) then
                    call fail_test(tests(i), 'cannot select cases of '// &
                        trim(tests(i)%name)//': '//listing%reason)
                else if (listing%reason /= NO_PROTOCOL_REASON .and. &
                        listing%reason /= 'cannot read the executable') then
                    call progress_note('fo: '//trim(tests(i)%name)// &
                        ' runs as one case: '//listing%reason)
                end if
                call append_test(tests(i))
                cycle
            end if
            any_case = .false.
            do k = 1, size(listing%names)
                if (.not. case_matches(filter, listing%names(k)%s)) cycle
                any_case = .true.
                call case_run_setup(listing%adapter, listing%names(k)%s, args, env)
                call append_test(tests(i))
                out(n)%name = trim(tests(i)%name)//CASE_SEP//listing%names(k)%s
                out(n)%args = args
                if (len(env) > 0) out(n)%case_env = ';'//env
                call make_tmpfile('fo_test_case', out(n)%log)
                call test_policy(config, trim(out(n)%name), trim(out(n)%source), &
                    out(n)%retries, out(n)%slow_period, out(n)%slow_after)
            end do
            if (.not. any_case) then
                call fail_test(tests(i), 'no case of '//trim(tests(i)%name)// &
                    ' matches '//filter)
                call append_test(tests(i))
            end if
        end do
        call move_alloc(out, tests)
        n_tests = n

    contains

        subroutine append_test(test)
            type(current_test_t), intent(in) :: test
            type(current_test_t), allocatable :: grown(:)

            if (n >= size(out)) then
                allocate (grown(2*size(out)))
                grown(1:n) = out(1:n)
                call move_alloc(grown, out)
            end if
            n = n + 1
            out(n) = test
        end subroutine append_test

    end subroutine prepare_current_cases

    subroutine fail_test(test, message)
        !! A test that cannot run: failed with the message as its output.
        type(current_test_t), intent(inout) :: test
        character(len=*), intent(in) :: message
        integer :: u, ios

        test%ran = .true.
        test%exit = 1
        test%retries = 0
        open (newunit=u, file=trim(test%log), status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') 'fo: '//message
        close (u)
    end subroutine fail_test

    function selected_filter(name, selected_names, n_selected) result(filter)
        !! The newline-joined case globs of the `name::glob` selections.
        character(len=*), intent(in) :: name, selected_names(:)
        integer, intent(in) :: n_selected
        character(len=:), allocatable :: filter
        integer :: i, p

        filter = ''
        do i = 1, n_selected
            p = index(selected_names(i), CASE_SEP)
            if (p < 2) cycle
            if (trim(name) /= selected_names(i)(1:p - 1)) cycle
            call case_filter_add(filter, trim(selected_names(i)(p + len(CASE_SEP):)))
        end do
    end function selected_filter

    subroutine run_current_team(project_dir, execution_cwd, config, tests, n_tests)
        !! Run independent test executables as an OpenMP team, `FO_JOBS`-wide.
        !! A single flaky rerun happens inside the worker, so the recorded exit
        !! is the same one the serial runner would have reported.
        character(len=*), intent(in) :: project_dir, execution_cwd
        type(fpm_config_t), intent(in) :: config
        type(current_test_t), intent(inout) :: tests(:)
        integer, intent(in) :: n_tests

        integer :: i
        integer :: rerun_log
        integer :: team_width, n_shardable, shard_allow
        character(len=8) :: shard_txt
        integer(8) :: clk0, clk1, clk_rate

        ! The team is the concurrency. A conformance walker running inside a
        ! team member must not shard its own corpus on top of it: 24 test
        ! processes each opening 16 compiler children is oversubscription, and
        ! the measured cost is that every one of them gets slower (ffc suite:
        ! team 24 + shard 16 -> 361 s wall and a 1241 s test-time sum, team 24
        ! + serial shards -> 235 s wall and 779 s). A value the user exported
        ! still wins, because this only sets a default.
        ! A blanket 1 was the wrong answer. It fixed oversubscription by
        ! putting the ceiling on the wrong axis: the suite wall is not the
        ! link phase and not the sum, it is the single longest test. Measured
        ! on ffc, `test_conformance_gauntlet_smoke` alone runs 139.87 s, so
        ! no amount of parallelism across the other 499 gets the wall under
        ! 140 s (sum 736 s / 12 jobs = 61 s ideal, actual 262 s). The long
        ! conformance walkers carry their own corpus sharding, so they are
        ! allowed to use the cores the team is not holding, bounded so the
        ! total never exceeds the machine: cores left over, divided by how
        ! many tests may shard at once. Set once, not per test, because the
        ! environment is process-global and a parallel region would race it.
        if (n_tests > 1) then
            ! Team at a quarter of the machine: the four conformance walkers
            ! are the critical path (gauntlet_smoke 158 s at jobs=1,
            ! sampling 85 s, corpus 79 s, flake 63 s, w04n), and 495 short
            ! tests sum to ~570 s, so team 8 keeps their floor at ~71 s
            ! while the leftover 24 cores shard the walkers 6-wide -
            ! their walls divide by ~6 (w04n sum 954 s, wall 264 s).
            team_width = max(1, min(n_tests, native_jobs()/4))
            n_shardable = 0
            do i = 1, n_tests
                ! `is_slow_test` matches only names containing `_slow_`, and no
                ! conformance walker is named that - so with that predicate
                ! alone n_shardable stayed 0, the variable was never set, and
                ! the suite wall stayed at the floor set by the longest single
                ! test (test_conformance_gauntlet_smoke, ~145 s). The walkers
                ! are the long ones, so they are what gets the leftover cores.
                if (is_slow_test(tests(i)%name) .or. &
                    index(tests(i)%name, 'conformance') > 0) &
                    n_shardable = n_shardable + 1
            end do
            ! The default the walkers use when the user says nothing.
            shard_allow = 1
            if (n_shardable > 0) &
                shard_allow = max(1, (native_jobs() - team_width) / n_shardable)
            write(shard_txt, '(i0)') shard_allow
            call process_setenv_default('FFC_CONFORMANCE_JOBS', trim(shard_txt))
        end if
        ! Each OpenMP test program would otherwise start one thread per core, so
        ! a team of N concurrent tests runs N times the machine's threads. Their
        ! CPU time then multiplies and tests that need a second alone exceed the
        ! CPU budget. Give each test its share of the cores; a value the user
        ! exported wins.
        team_omp_threads = 0
        if (n_tests > 1) &
            team_omp_threads = max(1, native_jobs() / min(n_tests, native_jobs()))
        team_cases_done = 0
        call plan_memory_admission(project_dir, config, tests, n_tests)
        !$omp parallel do if (n_tests > 1) num_threads(max(1, min(n_tests, native_jobs()))) &
        !$omp& schedule(dynamic) private(i, rerun_log, clk0, clk1, clk_rate)
        do i = 1, n_tests
            call run_one_current_test(project_dir, execution_cwd, config, tests(i), &
                n_tests)
        end do
        !$omp end parallel do
        ! Reruns are serial, in isolation, with the machine to themselves.
        team_omp_threads = 0
        ! A failure may have lost a race with a concurrent test; rerun each once,
        ! serially and in isolation, to tell a genuine failure from flakiness.
        do i = 1, n_tests
            call rerun_failed_current_test(execution_cwd, config, tests(i))
        end do
    end subroutine run_current_team

    subroutine rerun_failed_current_test(execution_cwd, config, test)
        !! Retry a failed test alone, up to its retries times: a pass after a
        !! failure is FLAKY, never PASS. A timeout is not retried.
        character(len=*), intent(in) :: execution_cwd
        type(fpm_config_t), intent(in) :: config
        type(current_test_t), intent(inout) :: test

        character(len=512) :: rerun_log
        integer :: attempt

        if (.not. test%ran) return
        if (test%exit == 0 .or. test%exit == 124) return
        do attempt = 1, test%retries
            call make_tmpfile('fo_test_rerun', rerun_log)
            call run_test_binary(execution_cwd, test%bin, test%args, &
                rerun_log, config, is_slow_test(test%name), test%rerun_exit, &
                case_env=test%case_env, slow_period=test%slow_period, &
                slow_after=test%slow_after, label=trim(test%name))
            call delete_tmpfile(rerun_log)
            if (test%rerun_exit == 0) then
                test%flaky = .true.
                test%exit = 0
                return
            end if
            test%exit = test%rerun_exit
            if (test%exit == 124) return
        end do
    end subroutine rerun_failed_current_test

    subroutine run_one_current_test(project_dir, execution_cwd, config, test, &
            n_tests)
        !! One worker: run and time one test; reruns happen after the team. The
        !! completion line is written as the case finishes, so peers of a slow
        !! case are visible while it still runs; the log keeps scan order.
        character(len=*), intent(in) :: project_dir, execution_cwd
        type(fpm_config_t), intent(in) :: config
        type(current_test_t), intent(inout) :: test
        integer, intent(in) :: n_tests

        integer(8) :: clk0, clk1, clk_rate
        integer :: done
        character(len=16) :: status_text, count_text
        character(len=24) :: secs_text

        call system_clock(clk0, clk_rate)
        if (test%ran) return
        call admit_memory(test%need_kb)
        call run_test_binary(execution_cwd, test%bin, test%args, &
            test%log, config, is_slow_test(test%name), test%exit, test%cpu_secs, &
            case_env=test%case_env, slow_period=test%slow_period, &
            slow_after=test%slow_after, label=trim(test%name), &
            timeout_kind=test%timeout_kind)
        call process_last_run_meter(test%peak_kb, test%write_bytes)
        call release_memory(test%need_kb)
        call system_clock(clk1, clk_rate)
        test%ran = .true.
        if (clk_rate > 0) test%secs = real(clk1 - clk0) / real(clk_rate)
        status_text = 'PASS'
        if (test%exit == 124 .and. test%timeout_kind == TIMEOUT_MEMORY) then
            status_text = 'LIMIT'
        else if (test%exit == 124) then
            status_text = 'TIMEOUT'
        else if (test%exit /= 0) then
            status_text = 'fail (retrying)'
        end if
        write (secs_text, '(f0.2)') test%secs
        !$omp critical (fo_team_cases_done)
        team_cases_done = team_cases_done + 1
        done = team_cases_done
        !$omp end critical (fo_team_cases_done)
        write (count_text, '(i0,a,i0)') done, '/', n_tests
        ! fail (retrying) is provisional: a failure is rerun alone after the team, and the
        ! final verdict (FAIL or FLAKY) is in the report.
        call progress_note('fo: ['//trim(count_text)//'] '//trim(status_text)// &
            ' '//trim(test%name)//' '//trim(adjustl(secs_text))//'s')
    end subroutine run_one_current_test

    subroutine report_current_tests(project_dir, log_file, tests, n_tests, warn_s, &
            exitcode, wall_secs)
        !! Emit result lines in scan order, never in completion order, so the
        !! fail-name set does not depend on how wide the team ran. The team's
        !! wall clock is recorded once, so a summary can tell it from the sum of
        !! the per-case times.
        character(len=*), intent(in) :: project_dir, log_file
        type(current_test_t), intent(in) :: tests(:)
        integer, intent(in) :: n_tests, warn_s
        integer, intent(out) :: exitcode
        real, intent(in) :: wall_secs

        character(len=8) :: exit_str
        character(len=24) :: wall_text
        real :: secs
        integer :: i, u, ios

        exitcode = 0
        write (wall_text, '(f0.2)') wall_secs
        open (newunit=u, file=trim(log_file), position='append', status='old', &
            iostat=ios)
        if (ios == 0) then
            write (u, '(a)') 'TEST_WALL '//trim(adjustl(wall_text))
            close (u)
        end if
        do i = 1, n_tests
            if (.not. tests(i)%ran) cycle
            if (tests(i)%flaky) then
                call append_test_stdout_block(tests(i)%log, log_file, tests(i)%name)
            else if (tests(i)%exit == 0) then
                call append_log_file(tests(i)%log, log_file)
            else
                call append_test_stdout_block(tests(i)%log, log_file, tests(i)%name)
                if (tests(i)%exit == 124) then
                    call append_timeout_status(log_file, tests(i)%name)
                else
                    call append_test_status(log_file, tests(i)%name, tests(i)%exit)
                end if
                if (exitcode == 0) exitcode = tests(i)%exit
            end if
            if (tests(i)%flaky .and. test_strict_flaky()) then
                if (exitcode == 0) exitcode = 1
            end if
            if (tests(i)%flaky) then
                call append_flaky_status(log_file, tests(i)%name)
                call write_test_result_line(log_file, tests(i)%name, 'FLAKY', '-', &
                    tests(i)%secs)
            else if (tests(i)%exit == 124 .and. &
                    tests(i)%timeout_kind == TIMEOUT_MEMORY) then
                call write_test_result_line(log_file, tests(i)%name, 'LIMIT', &
                    '124', tests(i)%secs)
            else if (tests(i)%exit == 124) then
                call write_test_result_line(log_file, tests(i)%name, 'TIMEOUT', &
                    '124', tests(i)%secs)
            else if (tests(i)%exit == 0) then
                call write_test_result_line(log_file, tests(i)%name, 'PASS', '-', &
                    tests(i)%secs)
            else
                write (exit_str, '(i0)') tests(i)%exit
                call write_test_result_line(log_file, tests(i)%name, 'FAIL', &
                    trim(exit_str), tests(i)%secs)
            end if
            call write_test_cost_line(log_file, tests(i))
            call delete_tmpfile(tests(i)%log)
            secs = tests(i)%secs
            ! Warn by CPU time where known: wall time also measures host load.
            if (tests(i)%cpu_secs >= 0.0) secs = tests(i)%cpu_secs
            if (tests(i)%exit == 0 .and. secs >= real(warn_s)) &
                call warn_current_slow_test(tests(i)%name, secs, &
                tests(i)%cpu_secs >= 0.0, log_file)
        end do
    end subroutine report_current_tests

    subroutine warn_current_slow_test(name, secs, is_cpu, log_file)
        character(len=*), intent(in) :: name, log_file
        real, intent(in) :: secs
        logical, intent(in) :: is_cpu

        integer :: u, ios
        character(len=:), allocatable :: unit_text

        if (is_slow_test(name)) return
        unit_text = 's'
        if (is_cpu) unit_text = 's CPU'
        write (error_unit, '(a,f0.1,a)') 'fo: slow test '//trim(name)//' took ', &
            secs, unit_text//'; name it *_slow or speed it up'
        open (newunit=u, file=trim(log_file), position='append', status='old', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a,f0.1,a)') 'fo: warning: slow test '//trim(name)//' took ', &
            secs, unit_text//' (threshold above is advisory)'
        close (u)
    end subroutine warn_current_slow_test

    subroutine find_dep_artifacts(project_dir, config, dep_includes, n_dep_includes, &
            dep_objs, n_dep_objs, include_dev_deps)
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        character(len=512), allocatable, intent(inout) :: dep_includes(:)
        integer, intent(out) :: n_dep_includes
        character(len=512), allocatable, intent(inout) :: dep_objs(:)
        integer, intent(out) :: n_dep_objs
        logical, intent(in) :: include_dev_deps

        type(resolved_src_t), allocatable :: deps(:)
        type(resolved_src_t), allocatable :: devs(:)
        type(fpm_config_t), allocatable :: dep_config
        integer :: i, n_deps, n_devs, n_unresolved, ierr

        n_dep_includes = 0
        n_dep_objs = 0
        call reserve(dep_includes, 0)
        call reserve(dep_objs, 0)
        call fpm_config_allocate(dep_config)
        call resolve_dep_srcs(project_dir, deps, n_deps, n_unresolved, ierr)
        if (ierr /= 0) return
        n_devs = 0
        if (include_dev_deps) then
            call resolve_dev_dep_srcs(project_dir, devs, n_devs, ierr)
            if (ierr /= 0) n_devs = 0
        end if

        call append_library_include_dir(project_dir, config, &
            dep_includes, n_dep_includes)
        call collect_external_module_dirs(config%external_modules, &
            config%n_external_modules, dep_includes, n_dep_includes)
        do i = 1, n_deps
            call fpm_config_parse(deps(i)%dir, dep_config, ierr)
            if (ierr /= 0) cycle
            call append_library_include_dir(deps(i)%dir, dep_config, &
                dep_includes, n_dep_includes)
            call collect_external_module_dirs(dep_config%external_modules, &
                dep_config%n_external_modules, dep_includes, &
                n_dep_includes)
        end do
        do i = 1, n_devs
            call fpm_config_parse(devs(i)%dir, dep_config, ierr)
            if (ierr /= 0) cycle
            call append_library_include_dir(devs(i)%dir, dep_config, &
                dep_includes, n_dep_includes)
            call collect_external_module_dirs(dep_config%external_modules, &
                dep_config%n_external_modules, dep_includes, &
                n_dep_includes)
        end do
    end subroutine find_dep_artifacts

    subroutine append_library_include_dir(project_dir, config, &
            directories, n_directories)
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        character(len=512), allocatable, intent(inout) :: directories(:)
        integer, intent(inout) :: n_directories
        character(len=512) :: include_dir
        integer :: i, j
        logical :: exists

        do j = 1, config%n_include_dirs
            call join_path(project_dir, trim(config%include_dirs(j)), include_dir)
            inquire (file=trim(include_dir), exist=exists)
            if (.not. exists) cycle
            do i = 1, n_directories
                if (trim(directories(i)) == trim(include_dir)) exit
            end do
            if (i <= n_directories) cycle
            n_directories = n_directories + 1
            call reserve(directories, n_directories)
            directories(n_directories) = include_dir
        end do
    end subroutine append_library_include_dir


    subroutine compile_sources(project_dir, src_dir, app_dir, example_dir, &
            include_examples, mod_dir, obj_dir, &
            dep_includes, n_dep_includes, dep_objs, n_dep_objs, log_file, &
            src_objs, n_src_objs, is_prog_arr, exitcode, &
            n_compiled, flags, compiler, include_apps, config, use_cache, &
            declared_units, declared_flags, compile_database, declared_actions)
        character(len=*), intent(in) :: project_dir, src_dir, app_dir, example_dir
        logical, intent(in) :: include_examples
        character(len=*), intent(in) :: mod_dir, obj_dir, log_file
        character(len=*), intent(in) :: flags, compiler
        type(fpm_config_t), intent(in) :: config
        character(len=512), intent(in) :: dep_includes(:)
        integer, intent(in) :: n_dep_includes
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        character(len=512), allocatable, intent(inout) :: src_objs(:)
        integer, intent(out) :: n_src_objs
        logical, allocatable, intent(inout) :: is_prog_arr(:)
        integer, intent(out) :: exitcode, n_compiled
        logical, intent(in) :: include_apps
        logical, intent(in), optional :: use_cache

        type(scan_unit_t), intent(in), optional :: declared_units(:)
        character(len=*), intent(in), optional :: declared_flags(:)
        character(len=*), intent(in), optional :: compile_database
        !! Per declared unit the exact compiler, command tokens, module output
        !! directory and module search directories (CMake File API builds).
        type(native_action_t), intent(in), optional :: declared_actions(:)

        type(node_text_t), allocatable :: node_tokens(:), node_compiler(:)
        type(node_text_t), allocatable :: node_key_text(:), node_depfile(:)
        type(node_text_t), allocatable :: node_location(:)
        type(node_text_t), allocatable :: node_mod_dir(:)
        type(node_dirs_t), allocatable :: node_dirs(:)
        logical, allocatable :: node_fortran(:)
        integer, allocatable :: node_decl(:)
        !! Sources compiled with project-relative arguments (FO_CACHE_RELOCATABLE).
        logical, allocatable :: node_relocatable(:)
        type(compile_includes_t) :: includes
        type(compile_call_t) :: call_of
        type(key_inputs_memo_t) :: key_memo
        integer :: action_index
        logical :: with_actions
        type(scan_unit_t), allocatable :: units_a(:), units_b(:), units_c(:)
        type(scan_unit_t), allocatable :: all_units(:)
        integer :: na, nb, nc, n_all, i, ii, ierr, node_id, declared_index
        type(dag_t) :: dag
        character(len=MAX_PATH), allocatable :: filenames(:)
        logical, allocatable :: is_prog(:), is_test_arr(:)
        integer, allocatable :: topo_order(:), node_levels(:)
        integer :: n_order, n_levels, lvl, total_source
        logical :: has_cycle
        logical :: allow_cache
        character(len=512) :: obj_path
        character(len=512), allocatable :: cfiles(:)
        character(len=MAX_PATH), allocatable :: compdb_sources(:)
        character(len=512), allocatable :: compdb_objects(:)
        character(len=4096), allocatable :: source_flags(:), compdb_flags(:)
        character(len=4096), allocatable :: source_key_flags(:)
        integer :: n_cfiles, n_fortran_objs
        integer :: n_compdb
        type(resolved_src_t), allocatable :: deps(:)
        integer :: n_deps_resolved
        logical, allocatable :: selected(:)
        integer, allocatable :: n_unmet(:), rdep_ptr(:), rdep_idx(:), roots(:)
        integer :: libs_left, failed_node, failed_exit
        logical :: programs_selected, build_failed

        type(cache_t) :: c
        integer :: cache_ierr
        character(len=HASH_LEN), allocatable :: old_mod_keys(:), new_mod_keys(:)
        logical, allocatable :: smod_cacheable(:)
        integer :: n_max
        type(source_interfaces_t), allocatable :: interfaces(:)
        character(len=MAX_PATH) :: fname_local

        n_src_objs = 0
        call reserve(src_objs, 0)
        call reserve(is_prog_arr, 0)
        is_prog_arr = .false.
        exitcode = 0
        n_compiled = 0


        if (present(declared_units)) then
            n_all = size(declared_units)
            all_units = declared_units
            n_deps_resolved = 0
        else
            if (include_apps) call prefetch_project_dirs(project_dir, src_dir, config)
            call scan_dir(trim(project_dir)//'/'//trim(src_dir), units_a, na, ierr)
            if (include_apps) then
                call scan_project_app_units(project_dir, config, units_b, nb, ierr)
                if (ierr /= 0) then
                    exitcode = ierr
                    return
                end if
            else
                allocate (units_b(0))
                nb = 0
            end if
            nc = 0
            if (include_examples) then
                call scan_project_example_units(project_dir, config, units_c, nc, ierr)
                if (ierr /= 0) then
                    exitcode = ierr
                    return
                end if
            end if

            n_all = na
            call move_alloc(units_a, all_units)
            call append_unique_source_units(all_units, n_all, units_b, nb)
            if (nc > 0) call append_unique_source_units(all_units, n_all, units_c, nc)

            ! Fold path dependencies and any missing external-dependency module
            ! providers into the same source-ordered native DAG.
            call add_dep_sources(project_dir, all_units, n_all, deps, n_deps_resolved)
            ! fpm builds examples against the dev-dependencies as well.
            if (nc > 0 .and. include_apps) call add_dev_dep_sources(project_dir, all_units, n_all)
        end if

        call validate_module_naming(config, all_units(:n_all), deps, &
            n_deps_resolved, exitcode)
        if (exitcode /= 0) return

        call build_dag_from_units(all_units, n_all, dag, filenames, is_test_arr, is_prog)
        n_max = size(filenames)
        allocate (topo_order(n_max), node_levels(n_max))
        allocate (old_mod_keys(n_max), new_mod_keys(n_max))
        allocate (smod_cacheable(n_max))
        allocate (interfaces(n_max))
        allocate (compdb_sources(n_max), compdb_objects(n_max))
        allocate (source_flags(n_max), compdb_flags(n_max))
        allocate (source_key_flags(n_max))
        call dag_topo_sort(dag, topo_order, n_order, has_cycle)
        if (has_cycle) then
            write(error_unit, '(a)') 'fo: cyclic Fortran module dependency: '// &
                dag_cycle_path(dag, topo_order, n_order)
            exitcode = 1
            return
        end if
        call dag_levels(dag, topo_order, n_order, node_levels, n_levels)
        call remove_shadow_mods(project_dir, dag)
        call package_source_flags(filenames, flags, config, deps, n_deps_resolved, &
            source_flags, exitcode)
        if (exitcode /= 0) return
        with_actions = present(declared_actions)
        allocate (node_tokens(n_max), node_compiler(n_max))
        allocate (node_key_text(n_max), node_location(n_max))
        allocate (node_mod_dir(n_max), node_depfile(n_max))
        allocate (node_dirs(n_max), node_fortran(n_max), node_decl(n_max))
        node_fortran = .true.
        node_decl = 0
        allocate (node_relocatable(n_max))
        node_relocatable = .false.
        call compile_includes(project_dir, mod_dir, dep_includes(:n_dep_includes), &
            .not. with_actions .and. .not. present(declared_flags), includes)
        if (present(declared_flags)) then
            do i = 1, n_order
                node_id = topo_order(i)
                declared_index = node_id
                if (declared_index > n_all) declared_index = 0
                if (declared_index > 0) then
                    if (trim(all_units(declared_index)%filename) /= &
                        trim(filenames(node_id))) declared_index = 0
                end if
                if (declared_index == 0) then
                    do declared_index = 1, n_all
                        if (trim(all_units(declared_index)%filename) == &
                            trim(filenames(node_id))) exit
                    end do
                end if
                if (declared_index > n_all) cycle
                node_decl(node_id) = declared_index
                source_flags(node_id) = declared_flags(declared_index)
            end do
        end if

        old_mod_keys = ''
        new_mod_keys = ''
        smod_cacheable = .true.
        call load_mod_keys(mod_dir, dag, n_order, topo_order, old_mod_keys)
        call cache_init(c, cache_ierr, compile=.true.)
        allow_cache = .true.
        if (present(use_cache)) allow_cache = use_cache
        if (.not. allow_cache) cache_ierr = 1

        total_source = 0
        n_compdb = 0
        do i = 1, n_order
            node_id = topo_order(i)
            if (is_test_arr(node_id)) cycle
            if (len_trim(filenames(node_id)) == 0) cycle
            if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                project_dir, app_dir)) cycle
            if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                project_dir, example_dir)) cycle
            if (is_prog(node_id) .and. .not. app_program_selected( &
                filenames(node_id), project_dir, app_dir, config)) cycle
            call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
            node_tokens(node_id)%s = ''
            node_compiler(node_id)%s = ''
            node_mod_dir(node_id)%s = mod_dir
            node_depfile(node_id)%s = ''
            node_location(node_id)%s = ''
            if (with_actions .and. node_decl(node_id) > 0) then
                action_index = node_decl(node_id)
                call prepare_action_node(declared_actions(action_index), &
                    filenames(node_id), obj_path, obj_dir, project_dir, &
                    node_tokens(node_id)%s, &
                    node_compiler(node_id)%s, node_key_text(node_id)%s, &
                    node_location(node_id)%s, &
                    node_depfile(node_id)%s, node_dirs(node_id)%d, &
                    node_mod_dir(node_id)%s, node_fortran(node_id), exitcode)
                if (exitcode /= 0) then
                    write (error_unit, '(a)') &
                        'native CMake: unusable compile action for '// &
                        trim(filenames(node_id))
                    return
                end if
                call fs_make_dir(node_mod_dir(node_id)%s)
            end if
            if (node_fortran(node_id)) then
                call source_module_names(all_units, n_all, filenames(node_id), &
                    interfaces(node_id)%modules)
                call source_smod_names(filenames(node_id), &
                    interfaces(node_id)%submodules, smod_cacheable(node_id))
            else
                allocate (interfaces(node_id)%modules(0), &
                    interfaces(node_id)%submodules(0))
            end if
            total_source = total_source + 1
            n_compdb = n_compdb + 1
            compdb_sources(n_compdb) = filenames(node_id)
            compdb_flags(n_compdb) = source_flags(node_id)
            ! Construct deferred-length compiler policy strings before workers
            ! start. Some gfortran versions use process-global result-length
            ! temporaries even for recursive deferred-length functions.
            if (present(declared_flags)) then
                source_key_flags(node_id) = 'native-declared-v1'//new_line('a')// &
                    trim(source_flags(node_id))
            else
                source_key_flags(node_id) = compile_key_flags(source_flags(node_id))
            end if
            if (.not. allocated(node_dirs(node_id)%d)) then
                call plan_compile(project_dir, trim(filenames(node_id)), &
                    trim(source_flags(node_id)), trim(source_key_flags(node_id)), &
                    includes, dep_includes(:n_dep_includes), key_memo, call_of)
                if (.not. call_of%cacheable) smod_cacheable(node_id) = .false.
                node_relocatable(node_id) = call_of%relocatable
                node_location(node_id)%s = call_of%source
                node_tokens(node_id)%s = call_of%tokens
                source_key_flags(node_id) = call_of%key_text
            end if
            if (size(interfaces(node_id)%modules) > 1) &
                source_key_flags(node_id) = trim(source_key_flags(node_id))// &
                '|fo-interface-vector-v1'
            call make_obj_path(filenames(node_id), project_dir, obj_dir, &
                compdb_objects(n_compdb))
        end do
        call progress_begin('build', total_source)

        ! Every selected unit is built as soon as the units it uses are, with no
        ! barrier between levels (the dependency-driven schedule of fpm's
        ! backend). The library archive starts once the last library unit is
        ! done while programs still compile.
        allocate (selected(n_max), n_unmet(n_max), rdep_ptr(n_max + 1))
        selected = .false.
        do i = 1, n_order
            node_id = topo_order(i)
            if (is_test_arr(node_id)) cycle
            if (len_trim(filenames(node_id)) == 0) cycle
            if (.not. include_apps .and. source_is_in_dir( &
                filenames(node_id), project_dir, app_dir)) cycle
            if (.not. include_apps .and. source_is_in_dir( &
                filenames(node_id), project_dir, example_dir)) cycle
            if (is_prog(node_id) .and. .not. app_program_selected( &
                filenames(node_id), project_dir, app_dir, config)) cycle
            selected(node_id) = .true.
        end do
        call dependents_index(dag, selected, n_unmet, rdep_ptr, rdep_idx)
        libs_left = count(selected(:dag%n_nodes) .and. .not. is_prog(:dag%n_nodes))
        programs_selected = any(selected(:dag%n_nodes) .and. is_prog(:dag%n_nodes))

        if (cache_ierr == 0) then
            failed_node = 0
            failed_exit = 0
            build_failed = .false.
            ! The roots are fixed before any unit runs: a running unit already
            ! counts down n_unmet and starts the units it completes.
            roots = pack(topo_order(:n_order), selected(topo_order(:n_order)) .and. &
                n_unmet(topo_order(:n_order)) == 0)
            !$omp parallel num_threads(max(1, native_jobs()))
            !$omp single
            do i = 1, size(roots)
                node_id = roots(i)
                !$omp task firstprivate(node_id)
                call build_unit(node_id)
                !$omp end task
            end do
            !$omp end single
            !$omp end parallel
            if (failed_node > 0) then
                call append_compile_failure_source(log_file, filenames(failed_node))
                call progress_end()
                exitcode = failed_exit
                return
            end if
            if (with_actions) then
                call save_mod_keys(obj_dir, dag, n_order, topo_order, new_mod_keys)
            else
                call save_mod_keys(mod_dir, dag, n_order, topo_order, new_mod_keys)
            end if
        else
            if (includes%shared) call append_compile_directory('', project_dir, log_file)
            do i = 1, n_order
                node_id = topo_order(i)
                if (len_trim(filenames(node_id)) == 0) cycle
                if (is_test_arr(node_id)) cycle
                if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                    project_dir, app_dir)) cycle
                if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                    project_dir, example_dir)) cycle
                if (is_prog(node_id) .and. .not. app_program_selected( &
                    filenames(node_id), project_dir, app_dir, config)) cycle
                call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
                fname_local = filenames(node_id)
                if (len(node_location(node_id)%s) > 0) &
                    fname_local = node_location(node_id)%s
                call compile_f90(project_dir, fname_local, obj_path, &
                    node_tokens(node_id)%s, log_file, exitcode, &
                    exact_flags=present(declared_flags), &
                    compiler=node_compiler(node_id)%s, &
                    relocatable=node_relocatable(node_id))
                if (exitcode /= 0) then
                    call progress_end()
                    return
                end if
                call progress_step()
                n_compiled = n_compiled + 1
            end do
        end if
        call progress_end()

        if (present(declared_flags)) then
            if (present(compile_database)) then
                call compdb_write(compile_database, project_dir, compdb_sources, &
                    compdb_objects, n_compdb, fc_command(), '', includes%absolute, &
                    flags, compdb_flags)
            end if
        else
            call compdb_write(trim(project_dir)//'/build/compile_commands.json', &
                project_dir, compdb_sources, compdb_objects, n_compdb, &
                fc_command(), fc_base_flags(), includes%absolute, flags, compdb_flags)
        end if

        do i = 1, n_order
            node_id = topo_order(i)
            if (len_trim(filenames(node_id)) == 0) cycle
            if (is_test_arr(node_id)) cycle
            if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                project_dir, app_dir)) cycle
            if (.not. include_apps .and. source_is_in_dir(filenames(node_id), &
                project_dir, example_dir)) cycle
            if (is_prog(node_id) .and. .not. app_program_selected( &
                filenames(node_id), project_dir, app_dir, config)) cycle
            call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
            n_src_objs = n_src_objs + 1
            call reserve(src_objs, n_src_objs)
            call reserve(is_prog_arr, n_src_objs)
            src_objs(n_src_objs) = obj_path
            is_prog_arr(n_src_objs) = is_prog(node_id)
        end do

        if (present(declared_units)) return
        call collect_c_family(trim(project_dir)//'/'//trim(src_dir), &
            cfiles, n_cfiles)
        n_fortran_objs = n_src_objs
        call compile_c_family(cfiles, n_cfiles, project_dir, project_dir, obj_dir, &
            log_file, src_objs, n_src_objs, exitcode, .true.)
        if (exitcode /= 0) return
        call reserve(is_prog_arr, n_src_objs)
        is_prog_arr(n_fortran_objs + 1:n_src_objs) = .false.
        deallocate (cfiles)

        call compile_dep_c_sources(deps, n_deps_resolved, project_dir, obj_dir, &
            log_file, src_objs, n_src_objs, exitcode, is_prog_arr)

    contains

        subroutine start_library_archive()
            !! The archive link_app_binaries asks for: every selected library
            !! object in topological order, keyed like the link.
            character(len=512), allocatable :: lib_objs(:)
            character(len=512) :: obj_path
            character(len=HASH_LEN) :: base_digest
            integer :: k, node, n_lib

            allocate (lib_objs(n_order))
            n_lib = 0
            do k = 1, n_order
                node = topo_order(k)
                if (len_trim(filenames(node)) == 0 .or. is_test_arr(node)) cycle
                if (is_prog(node)) cycle
                if (.not. include_apps .and. (source_is_in_dir(filenames(node), &
                    project_dir, app_dir) .or. source_is_in_dir(filenames(node), &
                    project_dir, example_dir))) cycle
                call make_obj_path(filenames(node), project_dir, obj_dir, obj_path)
                n_lib = n_lib + 1
                lib_objs(n_lib) = obj_path
            end do
            if (n_lib == 0) return
            call link_base_digest(project_dir, lib_objs, n_lib, dep_objs, n_dep_objs, &
                config%link_libs, config%n_link_libs, base_digest)
            call archive_objects_start(project_dir, lib_objs, n_lib, base_digest)
        end subroutine start_library_archive

        subroutine publish_unit(node_id, unit_key)
            !! Interface key, cache publication and ledger of a compiled unit;
            !! independent per unit, so workers run it concurrently.
            integer, intent(in) :: node_id
            character(len=HASH_LEN), intent(inout) :: unit_key
            character(len=512) :: obj_path
            character(len=HASH_LEN) :: post_key
            character(len=HASH_LEN) :: output_id, object_hash
            logical :: post_complete
            integer :: cache_ierr

            call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
            call get_interface_key(interfaces(node_id), node_mod_dir(node_id)%s, &
                new_mod_keys(node_id))
            if (len(node_depfile(node_id)%s) > 0 .and. len_trim(unit_key) > 0) then
                ! The compiler just wrote the headers this source includes;
                ! the action is keyed by their content.
                call unit_cache_key(all_units, n_all, dag, filenames(node_id), &
                    new_mod_keys, node_dirs(node_id)%d, node_mod_dir(node_id)%s, &
                    compiler, node_key_text(node_id)%s, node_depfile(node_id)%s, &
                    post_key, post_complete)
                if (post_complete) unit_key = post_key
            end if
            if (len_trim(unit_key) > 0 .and. smod_cacheable(node_id)) then
                call cache_store_action(c, unit_key, obj_path, &
                    node_mod_dir(node_id)%s, interfaces(node_id)%modules, output_id, &
                    cache_ierr, smod_names=interfaces(node_id)%submodules)
                if (cache_ierr == 0) call remote_cache_put(unit_key, obj_path, &
                    node_mod_dir(node_id)%s, interfaces(node_id)%modules, &
                    interfaces(node_id)%submodules)
            end if
            call ledger_write(obj_path, unit_key, interfaces(node_id), &
                node_mod_dir(node_id)%s, new_mod_keys(node_id))
            ! The link key hashes every library object after the last compile;
            ! hashing it here moves that work into the parallel phase.
            call hash_mod_file(obj_path, object_hash)
        end subroutine publish_unit

        recursive subroutine build_unit(node_id)
            !! Restore or compile one unit whose dependencies are built, then
            !! start every dependent unit whose last dependency it was.
            integer, intent(in) :: node_id
            character(len=HASH_LEN) :: unit_key
            character(len=512) :: obj_path, unit_log
            character(len=:), allocatable :: location
            integer :: unit_exit, e, k, left, smod_index
            logical :: complete, hit, depfile_exists, stop_now
            character(len=HASH_LEN) :: remote_output_id
            integer :: remote_store_ierr

            !$omp atomic read
            stop_now = build_failed
            if (stop_now) return
            !$omp flush
            unit_key = ''
            hit = .false.
            complete = .false.
            location = filenames(node_id)
            if (len(node_location(node_id)%s) > 0) location = node_location(node_id)%s
            if (allocated(node_dirs(node_id)%d)) then
                if (len(node_depfile(node_id)%s) > 0) then
                    inquire (file=node_depfile(node_id)%s, exist=depfile_exists)
                    if (.not. depfile_exists) call scan_header_dependencies(project_dir, &
                        node_compiler(node_id)%s, node_tokens(node_id)%s, &
                        trim(location), node_depfile(node_id)%s)
                end if
                call unit_cache_key(all_units, n_all, dag, filenames(node_id), &
                    new_mod_keys, node_dirs(node_id)%d, node_mod_dir(node_id)%s, &
                    compiler, node_key_text(node_id)%s, node_depfile(node_id)%s, &
                    unit_key, complete)
            else
                call unit_cache_key(all_units, n_all, dag, filenames(node_id), &
                    new_mod_keys, dep_includes(:n_dep_includes), mod_dir, compiler, &
                    trim(source_key_flags(node_id)), '', unit_key, complete)
            end if
            if (.not. complete) unit_key = ''
            call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
            if (complete) then
                ! The outputs on disk are still those of this action.
                if (ledger_hit(obj_path, unit_key, interfaces(node_id), &
                    node_mod_dir(node_id)%s, new_mod_keys(node_id))) then
                    hit = .true.
                else if (smod_cacheable(node_id)) then
                    call cache_restore_action(c, unit_key, obj_path, &
                        node_mod_dir(node_id)%s, hit, &
                        required_mod_names=interfaces(node_id)%modules, &
                        required_smod_names=interfaces(node_id)%submodules)
                    if (.not. hit .and. remote_cache_enabled()) then
                        ! A result another machine compiled; kept locally too.
                        call remote_cache_fetch(unit_key, obj_path, &
                            node_mod_dir(node_id)%s, interfaces(node_id)%modules, &
                            interfaces(node_id)%submodules, fetched=hit)
                        if (hit) call cache_store_action(c, unit_key, obj_path, &
                            node_mod_dir(node_id)%s, interfaces(node_id)%modules, &
                            remote_output_id, remote_store_ierr, &
                            smod_names=interfaces(node_id)%submodules)
                    end if
                    if (hit) then
                        call get_interface_key(interfaces(node_id), &
                            node_mod_dir(node_id)%s, new_mod_keys(node_id))
                        call ledger_write(obj_path, unit_key, interfaces(node_id), &
                            node_mod_dir(node_id)%s, new_mod_keys(node_id))
                    end if
                end if
            end if

            if (.not. hit) then
                !$omp critical (fo_compile_tmpfile)
                call make_tmpfile('fo_compile', unit_log)
                !$omp end critical (fo_compile_tmpfile)
                do smod_index = 1, size(interfaces(node_id)%submodules)
                    call fs_remove_file(trim(node_mod_dir(node_id)%s)//'/'// &
                        trim(interfaces(node_id)%submodules(smod_index))//'.smod')
                end do
                call compile_f90(project_dir, location, obj_path, &
                    node_tokens(node_id)%s, unit_log, unit_exit, &
                    exact_flags=present(declared_flags), &
                    compiler=node_compiler(node_id)%s, &
                    relocatable=node_relocatable(node_id))
                ! A compiler launch from a crowded process can fail transiently
                ! (exec returning ENOENT for a present compiler): retry once. A
                ! genuine diagnostic fails again and is reported normally.
                if (unit_exit /= 0) then
                    call truncate_file(trim(unit_log))
                    call compile_f90(project_dir, location, obj_path, &
                        node_tokens(node_id)%s, unit_log, unit_exit, &
                        exact_flags=present(declared_flags), &
                        compiler=node_compiler(node_id)%s, &
                        relocatable=node_relocatable(node_id))
                end if
                if (unit_exit == 0) call publish_unit(node_id, unit_key)
                !$omp critical (fo_compile_log)
                if (node_relocatable(node_id)) &
                    call append_compile_directory(trim(unit_log), project_dir, log_file)
                call append_log_file(trim(unit_log), log_file)
                if (unit_exit /= 0 .and. failed_node == 0) then
                    failed_node = node_id
                    failed_exit = unit_exit
                end if
                !$omp end critical (fo_compile_log)
                call delete_tmpfile(unit_log)
                if (unit_exit /= 0) then
                    !$omp atomic write
                    build_failed = .true.
                    return
                end if
                !$omp atomic update
                n_compiled = n_compiled + 1
            end if
            call progress_step()
            !$omp flush

            if (.not. is_prog(node_id)) then
                !$omp atomic capture
                libs_left = libs_left - 1
                left = libs_left
                !$omp end atomic
                if (left == 0 .and. programs_selected .and. &
                    .not. present(declared_units)) call start_library_archive()
            end if
            do e = rdep_ptr(node_id), rdep_ptr(node_id + 1) - 1
                k = rdep_idx(e)
                !$omp atomic capture
                n_unmet(k) = n_unmet(k) - 1
                left = n_unmet(k)
                !$omp end atomic
                if (left == 0) then
                    !$omp task firstprivate(k)
                    call build_unit(k)
                    !$omp end task
                end if
            end do
        end subroutine build_unit
    end subroutine compile_sources

    logical function app_program_selected(source, project_dir, app_dir, config) &
            result(selected)
        character(len=*), intent(in) :: source, project_dir, app_dir
        type(fpm_config_t), intent(in) :: config
        character(len=MAX_PATH) :: declared, normalized
        integer :: i

        call normalize_path(source, normalized)
        do i = 1, config%n_exes
            call join_path(project_dir, trim(config%exes(i)%source_dir)//'/'// &
                trim(config%exes(i)%main), declared)
            if (normalized == declared) then
                selected = .true.
                return
            end if
        end do
        if (source_is_in_dir(source, project_dir, app_dir)) then
            selected = config%auto_executables
            return
        end if
        selected = .false.
        do i = 1, config%n_exes
            if (source_is_in_dir(source, project_dir, &
                config%exes(i)%source_dir)) return
        end do
        selected = .true.
    end function app_program_selected

    subroutine source_smod_names(path, names, cacheable)
        character(len=*), intent(in) :: path
        character(len=2 * MAX_NAME + 1), allocatable, intent(out) :: names(:)
        logical, intent(out) :: cacheable
        character(len=512) :: line, lower, ancestor
        character(len=2 * MAX_NAME + 1) :: current_module, child, swap
        character(len=:), allocatable :: text, folded
        integer :: ios, open_pos, close_pos, colon_pos, comment_pos
        integer :: n_modules, n_submodules, i, j, at, hit, line_start, line_end

        allocate (names(0))
        current_module = ''
        cacheable = .true.
        n_modules = 0
        n_submodules = 0
        call read_text_file_alloc(trim(path), text, ios)
        if (ios /= 0) then
            cacheable = .false.
            return
        end if
        ! Every source is read on each build, and most lines name no module:
        ! jump from one line containing `module` to the next.
        folded = text
        call lowercase_inplace(folded)
        at = 1
        do while (at <= len(text))
            hit = index(folded(at:), 'module')
            if (hit == 0) exit
            hit = at + hit - 1
            line_start = index(text(:hit), achar(10), back=.true.) + 1
            line_end = index(text(hit:), achar(10))
            if (line_end == 0) then
                line_end = len(text)
            else
                line_end = hit + line_end - 2
            end if
            at = line_end + 2
            if (line_end >= line_start) then
                if (text(line_end:line_end) == achar(13)) line_end = line_end - 1
            end if
            ! A formatted read keeps the first 512 characters of a line.
            line = text(line_start:line_end)
            lower = adjustl(line)
            call lowercase_inplace(lower)
            comment_pos = index(lower, '!')
            if (comment_pos > 0) lower(comment_pos:) = ''
            if (index(lower(:max(1, len_trim(lower))), 'module') == 0) cycle
            if (starts_with_submodule(lower)) then
                n_submodules = n_submodules + 1
                open_pos = index(lower, '(')
                close_pos = index(lower, ')')
                if (close_pos <= open_pos + 1) then
                    cacheable = .false.
                    exit
                end if
                ancestor = adjustl(lower(open_pos + 1:close_pos - 1))
                colon_pos = index(ancestor, ':')
                if (colon_pos > 0) ancestor = ancestor(:colon_pos - 1)
                read (lower(close_pos + 1:), *, iostat=ios) child
                if (ios /= 0) then
                    cacheable = .false.
                    exit
                end if
                call append_smod_name(names, trim(ancestor)//'@'//trim(child))
                current_module = ''
                cycle
            end if
            ! A continuation line may start with an identifier such as
            ! `submodule_node`; only the keyword makes the scan unsure.
            if (index(lower, 'submodule') == 1 .and. &
                verify(lower(10:10), 'abcdefghijklmnopqrstuvwxyz0123456789_') /= 0) &
                cacheable = .false.
            if (index(lower, 'end module') == 1 .or. &
                index(lower, 'endmodule') == 1) current_module = ''
            if (index(lower, 'module ') == 1 .and. &
                index(lower, ' function ') == 0 .and. &
                index(lower, ' subroutine ') == 0 .and. &
                index(lower, ' procedure ') == 0) then
                read (lower(8:), *, iostat=ios) current_module
                if (ios /= 0) cacheable = .false.
                n_modules = n_modules + 1
                cycle
            end if
            ! A separate module procedure interface (`module subroutine`,
            ! `module function`) makes the compiler write the module's .smod;
            ! `module procedure` in a module is a generic interface entry.
            if (index(' '//trim(lower), ' module ') > 0 .and. &
                index(lower, 'end ') /= 1 .and. &
                (index(lower, ' subroutine ') > 0 .or. &
                index(lower, ' function ') > 0)) then
                if (len_trim(current_module) > 0) &
                    call append_smod_name(names, current_module)
            end if
        end do
        if (n_submodules > 1) cacheable = .false.
        if (n_submodules > 0 .and. n_modules > 0) cacheable = .false.
        do i = 2, size(names)
            j = i
            do while (j > 1)
                if (names(j) >= names(j - 1)) exit
                swap = names(j - 1)
                names(j - 1) = names(j)
                names(j) = swap
                j = j - 1
            end do
        end do
    end subroutine source_smod_names

    subroutine append_smod_name(names, name)
        character(len=2 * MAX_NAME + 1), allocatable, intent(inout) :: names(:)
        character(len=*), intent(in) :: name
        character(len=2 * MAX_NAME + 1), allocatable :: grown(:)
        integer :: n

        if (any(names == name)) return
        n = size(names)
        allocate (grown(n + 1))
        grown(:n) = names
        grown(n + 1) = name
        call move_alloc(grown, names)
    end subroutine append_smod_name

    subroutine lowercase_inplace(text)
        character(len=*), intent(inout) :: text

        integer :: i

        do i = 1, len_trim(text)
            if (text(i:i) >= 'A' .and. text(i:i) <= 'Z') then
                text(i:i) = achar(iachar(text(i:i)) + 32)
            end if
        end do
    end subroutine lowercase_inplace

    logical function starts_with_submodule(text) result(matches)
        character(len=*), intent(in) :: text

        integer :: open_pos

        matches = .false.
        if (index(text, 'submodule') /= 1) return
        open_pos = index(text, '(')
        if (open_pos == 0) return
        if (open_pos > 10) then
            if (len_trim(text(10:open_pos - 1)) > 0) return
        end if
        matches = .true.
    end function starts_with_submodule

    subroutine append_compile_failure_source(log_file, source_file)
        character(len=*), intent(in) :: log_file, source_file

        integer :: u, ios

        open (newunit=u, file=trim(log_file), position='append', iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') 'fo: failed source: '//trim(source_file)
        close (u)
    end subroutine append_compile_failure_source


    subroutine add_dep_sources(project_dir, all_units, n_all, deps, n_deps)
        !! Scan every transitive path-dependency's library source dir and append
        !! its module units to all_units. Program units in a dep are skipped: a
        !! dependency contributes a library, never an executable of ours. The
        !! resolved dep list is returned so the caller can also compile each
        !! dep's C sources for linking. All resolved library source providers
        !! join the native DAG.
        character(len=*), intent(in) :: project_dir
        type(scan_unit_t), allocatable, intent(inout) :: all_units(:)
        integer, intent(inout) :: n_all
        type(resolved_src_t), allocatable, intent(out) :: deps(:)
        integer, intent(out) :: n_deps
        type(scan_unit_t), allocatable :: ud(:), grown(:)
        integer :: n_unres, ierr, d, j, nu, old_n

        n_deps = 0
        call resolve_dep_srcs(project_dir, deps, n_deps, n_unres, ierr)
        if (ierr /= 0) return

        do d = 1, n_deps
            call scan_dir(trim(deps(d)%src_dir), ud, nu, ierr)
            if (ierr /= 0) cycle
            old_n = n_all
            allocate (grown(old_n + nu))
            if (old_n > 0) grown(1:old_n) = all_units(1:old_n)
            do j = 1, nu
                if (ud(j)%is_program) cycle
                n_all = n_all + 1
                grown(n_all) = ud(j)
            end do
            call move_alloc(grown, all_units)
        end do
    end subroutine add_dep_sources

    subroutine add_dev_dep_sources(project_dir, all_units, n_all)
        character(len=*), intent(in) :: project_dir
        type(scan_unit_t), allocatable, intent(inout) :: all_units(:)
        integer, intent(inout) :: n_all
        type(resolved_src_t), allocatable :: devs(:)
        type(scan_unit_t), allocatable :: found(:), modules(:)
        integer :: n_devs, d, j, n_found, n_modules, ierr

        call resolve_dev_dep_srcs(project_dir, devs, n_devs, ierr)
        if (ierr /= 0) return
        do d = 1, n_devs
            call scan_dir(trim(devs(d)%src_dir), found, n_found, ierr)
            if (ierr /= 0) cycle
            allocate (modules(n_found))
            n_modules = 0
            do j = 1, n_found
                if (found(j)%is_program) cycle
                n_modules = n_modules + 1
                modules(n_modules) = found(j)
            end do
            call append_unique_source_units(all_units, n_all, modules, n_modules)
            deallocate (modules)
        end do
    end subroutine add_dev_dep_sources

    subroutine validate_module_naming(root_config, units, deps, n_deps, exitcode)
        type(fpm_config_t), intent(in) :: root_config
        type(scan_unit_t), intent(in) :: units(:)
        type(resolved_src_t), intent(in) :: deps(:)
        integer, intent(in) :: n_deps
        integer, intent(out) :: exitcode
        type(fpm_config_t), allocatable :: package
        character(len=:), allocatable :: prefix
        character(len=MAX_NAME), allocatable :: module_names(:)
        integer :: i, d, owner, longest, n, ierr

        exitcode = 0
        if (.not. root_config%module_naming) return
        call fpm_config_allocate(package)
        do i = 1, size(units)
            if (len_trim(units(i)%module_name) == 0) cycle
            owner = 0
            longest = 0
            do d = 1, n_deps
                prefix = trim(deps(d)%src_dir)//'/'
                n = len(prefix)
                if (len_trim(units(i)%filename) < n) cycle
                if (units(i)%filename(:n) /= prefix) cycle
                if (n <= longest) cycle
                owner = d
                longest = n
            end do
            call source_module_names(units, size(units), units(i)%filename, &
                module_names)
            if (owner == 0) then
                call validate_manifest_modules(root_config, units(i)%filename, &
                    module_names, exitcode)
            else
                call fpm_config_parse(trim(deps(owner)%dir), package, ierr)
                if (ierr /= 0) then
                    exitcode = 1
                    return
                end if
                ! The root enforces dependency package names; a dependency's
                ! custom prefix is available only when its own policy enables it.
                package%module_naming = .true.
                call validate_manifest_modules(package, units(i)%filename, &
                    module_names, exitcode)
            end if
        end do
    end subroutine validate_module_naming

    subroutine validate_manifest_modules(config, filename, names, exitcode)
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: filename, names(:)
        integer, intent(inout) :: exitcode
        integer :: j

        do j = 1, size(names)
            if (valid_manifest_module_name(config, trim(names(j)))) cycle
            write (error_unit, '(a)') 'fo: module '//trim(names(j))// &
                ' in '//trim(filename)//' does not match package '// &
                trim(config%name)//' or its [build] module-naming prefix'
            exitcode = 1
        end do
    end subroutine validate_manifest_modules



    subroutine append_module_units(units, n_units, candidates, n_candidates)
        type(scan_unit_t), allocatable, intent(inout) :: units(:)
        integer, intent(inout) :: n_units
        type(scan_unit_t), intent(in) :: candidates(:)
        integer, intent(in) :: n_candidates

        type(scan_unit_t), allocatable :: grown(:)
        integer :: i, old_n

        old_n = n_units
        allocate (grown(old_n + n_candidates))
        if (old_n > 0) grown(1:old_n) = units(1:old_n)
        do i = 1, n_candidates
            if (candidates(i)%is_program) cycle
            n_units = n_units + 1
            grown(n_units) = candidates(i)
        end do
        call move_alloc(grown, units)
    end subroutine append_module_units

    subroutine compile_dep_c_sources(deps, n_deps, project_dir, obj_dir, &
            log_file, objects, n_objects, exitcode, is_prog_arr)
        !! Compile each dependency's C and C++ sources (e.g. fortfront's
        !! stdout_sanitizer.c) and append the objects to the link set, so symbols
        !! the dependency's Fortran calls into are resolved.
        type(resolved_src_t), intent(in) :: deps(:)
        integer, intent(in) :: n_deps
        character(len=*), intent(in) :: project_dir, obj_dir, log_file
        character(len=512), allocatable, intent(inout) :: objects(:)
        integer, intent(inout) :: n_objects
        integer, intent(inout) :: exitcode
        logical, allocatable, intent(inout), optional :: is_prog_arr(:)

        character(len=512), allocatable :: cfiles(:)
        integer :: d, first, n_cfiles

        do d = 1, n_deps
            call collect_c_family(trim(deps(d)%src_dir), cfiles, n_cfiles)
            first = n_objects + 1
            call compile_c_family(cfiles, n_cfiles, trim(deps(d)%dir), project_dir, &
                obj_dir, log_file, objects, n_objects, exitcode, .false.)
            if (exitcode /= 0) return
            if (.not. present(is_prog_arr)) cycle
            call reserve(is_prog_arr, n_objects)
            is_prog_arr(first:n_objects) = .false.
        end do
    end subroutine compile_dep_c_sources

    subroutine add_external_dep_keys(units, n_units, source_path, &
            dep_includes, n_dep_includes, dep_keys, n_dep)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units, n_dep_includes
        character(len=*), intent(in) :: source_path
        character(len=512), intent(in) :: dep_includes(:)
        character(len=HASH_LEN), allocatable, intent(out) :: dep_keys(:)
        integer, intent(inout) :: n_dep

        integer :: i, j
        character(len=512) :: modpath
        logical :: found

        n_dep = 0
        do i = 1, n_units
            if (trim(units(i)%filename) /= trim(source_path)) cycle
            ! Reserve one further key for the linked project library.
            allocate (dep_keys(units(i)%n_deps + 1))
            dep_keys = ''
            do j = 1, units(i)%n_deps
                ! Reachable test helpers have already compiled. Their .mod
                ! interfaces can change even when their object bytes do not.
                call find_dep_mod_file(units(i)%deps(j), dep_includes, &
                    n_dep_includes, modpath, found)
                if (.not. found) cycle
                n_dep = n_dep + 1
                call hash_mod_file(modpath, dep_keys(n_dep))
            end do
            return
        end do
        allocate (dep_keys(1))
        dep_keys = ''
    end subroutine add_external_dep_keys

    subroutine collect_dep_keys_source_order(units, n_units, dag, source_path, &
            mod_keys, dep_includes, &
            n_dep_includes, dep_keys, n_dep, complete, module_dir)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units, n_dep_includes
        character(len=*), intent(in) :: source_path, module_dir
        type(dag_t), intent(in) :: dag
        character(len=HASH_LEN), intent(in) :: mod_keys(:)
        character(len=512), intent(in) :: dep_includes(:)
        character(len=HASH_LEN), allocatable, intent(out) :: dep_keys(:)
        integer, intent(out) :: n_dep
        logical, intent(out) :: complete

        integer :: i, j, k, dep_id, n_copies
        character(len=512) :: modpath
        character(len=HASH_LEN), allocatable :: copies(:)
        logical :: found

        n_dep = 0
        complete = .true.
        allocate (copies(n_dep_includes + 1))
        do i = 1, n_units
            if (trim(units(i)%filename) /= trim(source_path)) cycle

            allocate (dep_keys(units(i)%n_deps))
            dep_keys = ''
            do j = 1, units(i)%n_deps
                if (scan_provides_name(units(i), units(i)%deps(j))) cycle
                dep_id = dag_find_source_provider(units, n_units, dag, units(i)%deps(j))
                if (dep_id > 0) then
                    if (len_trim(mod_keys(dep_id)) == 0) then
                        complete = .false.
                        return
                    end if
                    n_dep = n_dep + 1
                    dep_keys(n_dep) = mod_keys(dep_id)
                else
                    ! Every copy counts: the order of the module directories
                    ! of a declared command is not known here.
                    n_copies = 0
                    do k = 0, n_dep_includes
                        if (k == 0) then
                            call mod_file_in(units(i)%deps(j), module_dir, modpath, found)
                        else
                            call mod_file_in(units(i)%deps(j), dep_includes(k), modpath, &
                                found)
                        end if
                        if (.not. found) cycle
                        n_copies = n_copies + 1
                        call hash_mod_file(modpath, copies(n_copies))
                    end do
                    if (n_copies == 0) cycle
                    n_dep = n_dep + 1
                    dep_keys(n_dep) = copies(1)
                    if (n_copies > 1) dep_keys(n_dep) = cache_digest(copies, n_copies)
                end if
            end do
            return
        end do
        allocate (dep_keys(0))
    end subroutine collect_dep_keys_source_order

    subroutine mod_file_in(modname, dir, modpath, found)
        character(len=*), intent(in) :: modname, dir
        character(len=*), intent(out) :: modpath
        logical, intent(out) :: found
        integer :: i

        found = .false.
        modpath = ''
        if (len_trim(dir) == 0) return
        modpath = trim(dir)//'/'//trim(modname)//'.mod'
        i = len_trim(dir) + 2
        do while (i <= len_trim(modpath) - 4)
            if (modpath(i:i) >= 'A' .and. modpath(i:i) <= 'Z') &
                modpath(i:i) = achar(iachar(modpath(i:i)) + 32)
            i = i + 1
        end do
        inquire (file=trim(modpath), exist=found)
    end subroutine mod_file_in

    subroutine find_dep_mod_file(modname, dep_includes, n_dep_includes, modpath, &
            found)
        character(len=*), intent(in) :: modname
        character(len=512), intent(in) :: dep_includes(:)
        integer, intent(in) :: n_dep_includes
        character(len=*), intent(out) :: modpath
        logical, intent(out) :: found

        character(len=MAX_NAME) :: lower_name
        integer :: i

        found = .false.
        modpath = ''
        lower_name = modname
        do i = 1, len_trim(lower_name)
            if (lower_name(i:i) >= 'A' .and. lower_name(i:i) <= 'Z') then
                lower_name(i:i) = achar(iachar(lower_name(i:i)) + 32)
            end if
        end do

        do i = 1, n_dep_includes
            modpath = trim(dep_includes(i))//'/'//trim(lower_name)//'.mod'
            inquire (file=trim(modpath), exist=found)
            if (found) return
        end do
    end subroutine find_dep_mod_file

    subroutine load_mod_keys(mod_dir, dag, n_order, order, keys)
        character(len=*), intent(in) :: mod_dir
        type(dag_t), intent(in) :: dag
        integer, intent(in) :: n_order, order(n_order)
        character(len=HASH_LEN), intent(out) :: keys(:)

        character(len=512) :: hashfile
        character(len=MAX_NAME) :: label
        character(len=HASH_LEN) :: key
        integer :: u, ios, i, node_id

        keys = ''
        hashfile = trim(mod_dir)//'/mod_hashes.dat'
        open (newunit=u, file=hashfile, status='old', iostat=ios)
        if (ios /= 0) return
        do
            read (u, *, iostat=ios) label, key
            if (ios /= 0) exit
            if (len_trim(label) == 0) cycle
            do i = 1, n_order
                node_id = order(i)
                if (trim(dag%nodes(node_id)%label) == trim(label)) then
                    keys(node_id) = trim(key)
                    exit
                end if
            end do
        end do
        close (u)
    end subroutine load_mod_keys

    subroutine save_mod_keys(mod_dir, dag, n_order, order, keys)
        character(len=*), intent(in) :: mod_dir
        type(dag_t), intent(in) :: dag
        integer, intent(in) :: n_order, order(n_order)
        character(len=HASH_LEN), intent(in) :: keys(:)

        character(len=512) :: hashfile
        integer :: u, ios, i, node_id

        hashfile = trim(mod_dir)//'/mod_hashes.dat'
        open (newunit=u, file=hashfile, status='replace', iostat=ios)
        if (ios /= 0) return
        do i = 1, n_order
            node_id = order(i)
            if (len_trim(keys(node_id)) == 0) cycle
            write (u, '(a,1x,a)') trim(dag%nodes(node_id)%label), trim(keys(node_id))
        end do
        close (u)
    end subroutine save_mod_keys

    subroutine source_module_names(units, n_units, filename, names)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        character(len=*), intent(in) :: filename
        character(len=MAX_NAME), allocatable, intent(out) :: names(:)
        integer :: i, j, k, n
        character(len=MAX_NAME) :: swap

        allocate (names(0))
        if (.not. source_defines_module(filename)) return
        do i = 1, n_units
            if (trim(units(i)%filename) /= trim(filename)) cycle
            n = 0
            if (allocated(units(i)%additional_modules)) &
                n = size(units(i)%additional_modules)
            deallocate (names)
            allocate (names(n + 1))
            names(1) = units(i)%module_name
            do j = 1, n
                names(j + 1) = units(i)%additional_modules(j)
            end do
            do j = 2, size(names)
                k = j
                do while (k > 1)
                    if (names(k) >= names(k - 1)) exit
                    swap = names(k - 1)
                    names(k - 1) = names(k)
                    names(k) = swap
                    k = k - 1
                end do
            end do
            return
        end do
    end subroutine source_module_names

    subroutine ledger_files(obj_path, interfaces, mod_dir, files, n)
        !! The object and the module files a unit's result consists of.
        character(len=*), intent(in) :: obj_path, mod_dir
        type(source_interfaces_t), intent(in) :: interfaces
        character(len=MAX_PATH), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n
        integer :: i

        n = 1 + size(interfaces%modules) + size(interfaces%submodules)
        allocate (files(n))
        files(1) = obj_path
        do i = 1, size(interfaces%modules)
            files(1 + i) = trim(mod_dir)//'/'//trim(interfaces%modules(i))//'.mod'
        end do
        do i = 1, size(interfaces%submodules)
            files(1 + size(interfaces%modules) + i) = trim(mod_dir)//'/'// &
                trim(interfaces%submodules(i))//'.smod'
        end do
    end subroutine ledger_files

    logical function ledger_hit(obj_path, key, interfaces, mod_dir, iface_key)
        !! The unit's outputs are the ones the action `key` produced and have
        !! not changed since (same status), so no cache restore is needed.
        use fo_fs, only: fs_stat
        use, intrinsic :: iso_c_binding, only: c_long_long
        character(len=*), intent(in) :: obj_path, key, mod_dir
        type(source_interfaces_t), intent(in) :: interfaces
        character(len=HASH_LEN), intent(out) :: iface_key
        character(len=MAX_PATH), allocatable :: files(:)
        character(len=HASH_LEN) :: stored
        integer(c_long_long) :: mtime, size, want_mtime, want_size
        integer :: unit, ios, n, i
        logical :: ok

        ledger_hit = .false.
        iface_key = ''
        open (newunit=unit, file=trim(obj_path)//'.fokey', status='old', &
            action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) stored
        if (ios == 0) read (unit, '(a)', iostat=ios) iface_key
        if (ios /= 0 .or. stored /= key) then
            close (unit)
            return
        end if
        call ledger_files(obj_path, interfaces, mod_dir, files, n)
        do i = 1, n
            read (unit, *, iostat=ios) want_mtime, want_size
            if (ios /= 0) exit
            call fs_stat(trim(files(i)), mtime, size, ok)
            if (.not. ok .or. mtime /= want_mtime .or. size /= want_size) then
                ios = 1
                exit
            end if
        end do
        close (unit)
        ledger_hit = ios == 0
        if (.not. ledger_hit) iface_key = ''
    end function ledger_hit

    subroutine ledger_write(obj_path, key, interfaces, mod_dir, iface_key)
        !! Record which action produced a unit's outputs and their status.
        use fo_fs, only: fs_stat
        use, intrinsic :: iso_c_binding, only: c_long_long
        character(len=*), intent(in) :: obj_path, key, mod_dir, iface_key
        type(source_interfaces_t), intent(in) :: interfaces
        character(len=MAX_PATH), allocatable :: files(:)
        integer(c_long_long) :: mtime, size
        integer :: unit, ios, n, i
        logical :: ok

        if (len_trim(key) == 0) return
        call ledger_files(obj_path, interfaces, mod_dir, files, n)
        open (newunit=unit, file=trim(obj_path)//'.fokey', status='replace', &
            action='write', iostat=ios)
        if (ios /= 0) return
        write (unit, '(a)') trim(key)
        write (unit, '(a)') trim(iface_key)
        do i = 1, n
            call fs_stat(trim(files(i)), mtime, size, ok)
            if (.not. ok) then
                close (unit, status='delete')
                return
            end if
            write (unit, '(i0,1x,i0)') mtime, size
        end do
        close (unit)
    end subroutine ledger_write

    subroutine get_interface_key(interfaces, mod_dir, key)
        type(source_interfaces_t), intent(in) :: interfaces
        character(len=*), intent(in) :: mod_dir
        character(len=HASH_LEN), intent(out) :: key
        character(len=HASH_LEN), allocatable :: hashes(:)
        integer :: i, n

        key = ''
        n = size(interfaces%modules) + size(interfaces%submodules)
        allocate (hashes(n))
        do i = 1, size(interfaces%modules)
            call hash_mod_file(trim(mod_dir)//'/'//trim(interfaces%modules(i))// &
                '.mod', hashes(i))
        end do
        do i = 1, size(interfaces%submodules)
            call hash_mod_file(trim(mod_dir)//'/'//trim(interfaces%submodules(i))// &
                '.smod', hashes(size(interfaces%modules) + i))
        end do
        if (any(len_trim(hashes) == 0)) return
        if (n == 1) then
            key = hashes(1)
        else if (n > 1) then
            key = cache_digest(hashes, n)
        end if
    end subroutine get_interface_key

    subroutine remove_shadow_mods(project_dir, dag)
        !! Remove module files of this build that lie among the dependencies.
        character(len=*), intent(in) :: project_dir
        type(dag_t), intent(in) :: dag
        character(len=512), allocatable :: files(:)
        character(len=512) :: name
        character(len=MAX_NAME) :: label
        integer :: i, j, n_files

        call fs_collect_files(trim(project_dir)//'/build/dependencies', '', '.mod', '', &
            files, n_files)
        do j = 1, n_files
            name = files(j)(index(files(j), '/', back=.true.) + 1:)
            do i = 1, dag%n_nodes
                label = dag%nodes(i)%label
                call lowercase_inplace(label)
                if (trim(name) == trim(label)//'.mod') call fs_remove_file(trim(files(j)))
            end do
        end do
    end subroutine remove_shadow_mods

    subroutine append_compile_directory(compile_log, directory, log_file)
        !! Before the output of a compile that ran in directory with relative
        !! file names, say so, for readers of the log and of fo's diagnostics.
        character(len=*), intent(in) :: compile_log, directory, log_file
        integer :: unit, ios, log_size

        if (len(compile_log) > 0) then
            inquire (file=compile_log, size=log_size, iostat=ios)
            if (ios /= 0 .or. log_size <= 0) return
        end if
        open (newunit=unit, file=log_file, status='unknown', position='append', &
            action='write', iostat=ios)
        if (ios /= 0) return
        write (unit, '(a)') COMPILE_DIRECTORY_LINE//trim(directory)
        close (unit)
    end subroutine append_compile_directory

    subroutine append_log_file(src, dst)
        character(len=*), intent(in) :: src, dst
        call fs_append_file(trim(src), trim(dst))
        call fs_remove_file(trim(src))
    end subroutine append_log_file

    subroutine append_test_stdout_block(src, dst, name)
        !! Append a failing test's captured output to the master log wrapped in
        !! name-keyed delimiters, so downstream formatting can attribute stdout
        !! to a test regardless of where the TEST_RESULT summary lines land.
        character(len=*), intent(in) :: src, dst, name
        integer :: u, ios

        open (newunit=u, file=trim(dst), position='append', status='unknown', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') '--- stdout '//trim(name)//' ---'
        close (u)
        call fs_append_file(trim(src), trim(dst))
        open (newunit=u, file=trim(dst), position='append', status='old', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') '--- end stdout '//trim(name)//' ---'
        close (u)
    end subroutine append_test_stdout_block

    subroutine link_app_binaries(project_dir, config, bin_dir, app_bin_dir, src_objs, &
            n_src_objs, is_prog_arr, dep_objs, n_dep_objs, log_file, exitcode, &
            flags, use_cache)
        character(len=*), intent(in) :: project_dir, bin_dir, app_bin_dir, log_file
        type(fpm_config_t), intent(in) :: config
        character(len=512), intent(in) :: src_objs(:)
        integer, intent(in) :: n_src_objs
        logical, intent(in) :: is_prog_arr(:)
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        integer, intent(out) :: exitcode
        character(len=*), intent(in), optional :: flags
        logical, intent(in), optional :: use_cache

        integer :: i, n_lib, n_link_inputs, copy_rc, n_recorded
        character(len=512), allocatable :: recorded(:)
        character(len=512), allocatable :: lib_objs(:)
        character(len=512) :: prog_obj, bin_path, app_bin_path
        character(len=512) :: archive_path, link_inputs(1)
        character(len=128) :: prog_name
        character(len=:), allocatable :: link_flags
        type(cache_t) :: c
        integer :: cache_ierr
        character(len=HASH_LEN) :: base_digest, fixed_digest
        logical :: allow_cache

        link_flags = ''
        if (present(flags)) link_flags = flags
        exitcode = 0
        ! Switching off auto-discovery must not leave an old app binary
        ! addressable through `fo exec`. Re-materialize the selected targets;
        ! link-cache hits restore them without recompiling. Staging directories
        ! belong to concurrent producers, so only stale executables are removed.
        if (.not. config%auto_executables) then
            call remove_unselected_outputs(config, src_objs, n_src_objs, &
                is_prog_arr, bin_dir)
            call remove_unselected_outputs(config, src_objs, n_src_objs, &
                is_prog_arr, app_bin_dir)
            call fs_make_dir(trim(bin_dir))
        end if
        n_lib = 0
        allocate (lib_objs(n_src_objs))
        do i = 1, n_src_objs
            if (.not. is_prog_arr(i)) then
                n_lib = n_lib + 1
                lib_objs(n_lib) = src_objs(i)
            end if
        end do

        link_flags = with_cxx_runtime(link_flags, lib_objs(:n_lib), dep_objs(:n_dep_objs))

        ! Precompute the shared link inputs digest once, then link each program
        ! through the link cache (a relink is skipped on a digest hit).
        call cache_init(c, cache_ierr)
        allow_cache = .true.
        if (present(use_cache)) allow_cache = use_cache
        if (.not. allow_cache) cache_ierr = 1
        base_digest = ''
        if (cache_ierr == 0) call link_base_digest(project_dir, lib_objs, n_lib, dep_objs, &
            n_dep_objs, config%link_libs, config%n_link_libs, base_digest)
        call fs_make_dir(app_bin_dir)
        n_link_inputs = 0
        archive_path = ''
        if (n_lib > 0) then
            call archive_objects(project_dir, lib_objs, n_lib, archive_path, &
                log_file, exitcode, base_digest)
            if (exitcode /= 0) return
            n_link_inputs = 1
            link_inputs(1) = archive_path
        end if
        fixed_digest = ''
        if (len_trim(base_digest) > 0) call link_fixed_digest(project_dir, &
            lib_objs(:n_lib), link_inputs, 0, dep_objs, n_dep_objs, config%link_libs, &
            config%n_link_libs, fixed_digest)

        do i = 1, n_src_objs
            if (.not. is_prog_arr(i)) cycle
            prog_obj = src_objs(i)
            prog_name = app_binary_name(config, prog_obj)
            bin_path = trim(bin_dir)//'/'//trim(prog_name)
            call link_binary(project_dir, prog_obj, link_inputs, n_link_inputs, &
                dep_objs, n_dep_objs, config%link_libs, config%n_link_libs, bin_path, &
                log_file, exitcode, link_flags, c, base_digest, &
                fixed_digest=fixed_digest, members=lib_objs(:n_lib))
            if (exitcode /= 0) then
                if (len_trim(base_digest) == 0 .and. len_trim(archive_path) > 0) &
                    call remove_ephemeral_link_artifact(archive_path)
                return
            end if
            app_bin_path = trim(app_bin_dir)//'/'//trim(prog_name)
            call publish_app_copy(bin_path, app_bin_path, copy_rc)
            if (copy_rc /= 0) then
                write (error_unit, '(a)') 'fo: failed to create '//trim(app_bin_path)
                exitcode = 1
                if (len_trim(base_digest) == 0 .and. len_trim(archive_path) > 0) &
                    call remove_ephemeral_link_artifact(archive_path)
                return
            end if
        end do
        if (len_trim(base_digest) == 0 .and. len_trim(archive_path) > 0) then
            call remove_ephemeral_link_artifact(archive_path)
        else if (n_link_inputs > 0) then
            allocate (recorded(n_src_objs))
            n_recorded = 0
            do i = 1, n_src_objs
                if (.not. is_prog_arr(i)) cycle
                n_recorded = n_recorded + 1
                recorded(n_recorded) = trim(bin_dir)//'/'// &
                    trim(app_binary_name(config, src_objs(i)))
            end do
            call link_graph_record(project_dir, recorded, n_recorded, &
                link_inputs, n_link_inputs)
        end if
    end subroutine link_app_binaries

    subroutine publish_app_copy(source, final_path, copy_rc)
        !! Publish an app copy by rename from a private stage on the same
        !! filesystem. A running app binary keeps its inode, and readers of
        !! final_path see the old or the new complete image, never a partial copy.
        character(len=*), intent(in) :: source, final_path
        integer, intent(out) :: copy_rc

        character(len=1024) :: stage_dir, staged_output
        character(len=HASH_LEN) :: source_key, output_key
        integer :: reserve_rc
        logical :: valid_image

        ! A profile switch can miss the shared build stamp while its linked
        ! image and app copy are still current. Preserve that executable's inode.
        call cache_file_digest(source, source_key)
        call cache_file_digest(final_path, output_key)
        if (len_trim(source_key) > 0 .and. source_key == output_key) then
            call fs_find_executable(final_path, staged_output, valid_image)
            if (valid_image) then
                copy_rc = 0
                return
            end if
        end if
        call reserve_link_stage(final_path, stage_dir, staged_output, reserve_rc)
        if (reserve_rc /= 0) then
            copy_rc = 1
            return
        end if
        copy_rc = fs_copy_exec(trim(source), trim(staged_output))
        if (copy_rc == 0) then
            call native_image_valid(staged_output, valid_image)
            if (.not. valid_image) copy_rc = 1
        end if
        if (copy_rc == 0) copy_rc = fs_rename(trim(staged_output), trim(final_path))
        call fs_remove_tree(trim(stage_dir))
    end subroutine publish_app_copy

    subroutine remove_unselected_outputs(config, src_objs, n_src_objs, &
            is_prog_arr, dir)
        !! Remove published executables in dir that this build does not select.
        !! Selected executables are republished by the link; directories, such as
        !! another producer's staging stage, are never listed and never removed.
        type(fpm_config_t), intent(in) :: config
        character(len=512), intent(in) :: src_objs(:)
        integer, intent(in) :: n_src_objs
        logical, intent(in) :: is_prog_arr(:)
        character(len=*), intent(in) :: dir

        character(len=512), allocatable :: files(:)
        character(len=128), allocatable :: selected(:)
        character(len=512) :: base
        integer :: i, j, n_files, n_selected
        logical :: keep

        allocate (selected(n_src_objs))
        n_selected = 0
        do i = 1, n_src_objs
            if (.not. is_prog_arr(i)) cycle
            n_selected = n_selected + 1
            selected(n_selected) = app_binary_name(config, src_objs(i))
        end do
        call fs_collect_files(trim(dir), '', '', '', files, n_files, &
            recursive=.false.)
        do i = 1, n_files
            call file_basename(files(i), base)
            keep = .false.
            do j = 1, n_selected
                if (trim(base) == trim(selected(j))) keep = .true.
            end do
            if (.not. keep) call fs_remove_file(trim(files(i)))
        end do
    end subroutine remove_unselected_outputs

    subroutine link_base_digest(project_dir, lib_objs, n_lib, dep_objs, n_dep, link_libs, &
            n_link, digest)
        !! One digest standing for every shared link input: the library objects,
        !! the dependency objects, and the resolved external archives (hashed by
        !! content so a rebuilt liric.a relinks). Computed once per build; each
        !! per-program link folds in only its own object, so the link key is
        !! cheap and correct.
        character(len=*), intent(in) :: project_dir
        character(len=512), intent(in) :: lib_objs(:)
        integer, intent(in) :: n_lib
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link
        character(len=HASH_LEN), intent(out) :: digest

        character(len=HASH_LEN) :: lib_hash, h
        character(len=1024) :: token
        character(len=512), allocatable :: dirs(:)
        character(len=:), allocatable :: text
        integer :: n_dirs, n_env, i
        logical :: exists

        digest = ''
        call hash_lib_objs(lib_objs, n_lib, lib_hash)
        text = trim(lib_hash)//new_line('a')
        do i = 1, n_dep
            call hash_mod_file(dep_objs(i), h)
            text = text//trim(h)//' '//trim(dep_objs(i))//new_line('a')
        end do
        call build_lib_search_dirs(dirs, n_dirs, n_env)
        do i = 1, n_link
            call resolve_link_token(project_dir, trim(link_libs(i)), dirs, n_dirs, n_env, &
                token)
            inquire (file=trim(token), exist=exists)
            if (exists) then
                call hash_mod_file(trim(token), h)
                text = text//trim(h)//' '//trim(token)//new_line('a')
            else
                text = text//trim(token)//new_line('a')
            end if
        end do
        digest = text_content_key(text)
    end subroutine link_base_digest

    function text_content_key(text) result(key)
        !! hash_mod_file's key of a file holding exactly text, without the file:
        !! a scratch file would enter the persistent stat memo once per build.
        character(len=*), intent(in) :: text
        character(len=HASH_LEN) :: key
        character(len=512) :: parts(3)

        parts(1) = 'fx-payload-schema-1'
        parts(2) = 'mod'
        parts(3) = sha256_string(text)
        key = cache_digest(parts, 3)
    end function text_content_key

    subroutine prefetch_project_dirs(project_dir, src_dir, config)
        !! Library and program sources parse in one parallel cold prefetch.
        use fo_scan, only: prefetch_scan_dirs
        character(len=*), intent(in) :: project_dir, src_dir
        type(fpm_config_t), intent(in) :: config
        character(len=MAX_PATH), allocatable :: dirs(:)
        integer :: d

        allocate (dirs(config%n_exes + 2))
        dirs = ''
        dirs(1) = trim(project_dir)//'/'//trim(src_dir)
        dirs(2) = trim(project_dir)//'/'//trim(config%app_dir)
        do d = 1, config%n_exes
            if (trim(config%exes(d)%source_dir) == trim(config%app_dir)) cycle
            dirs(d + 2) = trim(project_dir)//'/'//trim(config%exes(d)%source_dir)
        end do
        call prefetch_scan_dirs(dirs)
    end subroutine prefetch_project_dirs

    subroutine scan_project_app_units(project_dir, config, units, n_units, ierr)
        !! Use the executable roots already declared and captured by the manifest.
        !! One collector serves native compilation, exec lookup and installation.
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n_units, ierr
        type(scan_unit_t), allocatable :: found(:)
        character(len=MAX_PATH) :: root, main_path
        integer :: d, j, n_found
        logical :: exists

        allocate (units(0))
        n_units = 0
        ierr = 0
        do d = 0, config%n_exes
            if (d == 0) then
                if (.not. config%auto_executables) cycle
                root = config%app_dir
                inquire (file=trim(project_dir)//'/'//trim(root), exist=exists)
                if (.not. exists) cycle
            else
                root = config%exes(d)%source_dir
                call join_path(project_dir, trim(root)//'/'// &
                    trim(config%exes(d)%main), main_path)
                inquire (file=trim(main_path), exist=exists)
                if (.not. exists) then
                    write (error_unit, '(a)') &
                        'fo: declared executable main does not exist: '//trim(main_path)
                    ierr = 1
                    return
                end if
                do j = 1, d - 1
                    if (trim(config%exes(j)%source_dir) == trim(root)) exit
                end do
                if (j < d) cycle
                if (config%auto_executables) then
                    if (trim(root) == trim(config%app_dir)) cycle
                end if
            end if
            call scan_dir(trim(project_dir)//'/'//trim(root), found, n_found, ierr)
            if (ierr /= 0) return
            call append_unique_source_units(units, n_units, found, n_found)
        end do
    end subroutine scan_project_app_units

    subroutine scan_project_example_units(project_dir, config, units, n_units, ierr)
        !! The automatic example directory, if enabled, and each declared
        !! example's own source directory, as fpm compiles them.
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n_units, ierr
        type(scan_unit_t), allocatable :: found(:)
        character(len=MAX_PATH) :: root
        integer :: d, j, n_found
        logical :: exists

        allocate (units(0))
        n_units = 0
        ierr = 0
        do d = 0, config%n_examples
            if (d == 0) then
                if (.not. config%auto_examples) cycle
                root = config%example_dir
            else
                root = config%examples(d)%source_dir
                do j = 1, d - 1
                    if (trim(config%examples(j)%source_dir) == trim(root)) exit
                end do
                if (j < d) cycle
                if (config%auto_examples .and. &
                    source_is_in_dir(trim(project_dir)//'/'//trim(root), project_dir, &
                    config%example_dir)) cycle
            end if
            inquire (file=trim(project_dir)//'/'//trim(root), exist=exists)
            if (.not. exists) cycle
            call scan_dir(trim(project_dir)//'/'//trim(root), found, n_found, ierr)
            if (ierr /= 0) return
            call append_unique_source_units(units, n_units, found, n_found)
        end do
    end subroutine scan_project_example_units

    subroutine append_unique_source_units(units, n_units, found, n_found)
        type(scan_unit_t), allocatable, intent(inout) :: units(:)
        integer, intent(inout) :: n_units
        type(scan_unit_t), intent(in) :: found(:)
        integer, intent(in) :: n_found
        type(scan_unit_t), allocatable :: merged(:)
        integer :: i, j, n_new

        allocate (merged(n_units + n_found))
        merged(:n_units) = units(:n_units)
        n_new = n_units
        do i = 1, n_found
            do j = 1, n_new
                if (trim(found(i)%filename) == trim(merged(j)%filename)) exit
            end do
            if (j <= n_new) cycle
            n_new = n_new + 1
            merged(n_new) = found(i)
        end do
        n_units = n_new
        call move_alloc(merged, units)
    end subroutine append_unique_source_units

    subroutine scan_project_test_units(project_dir, config, units, n_units, ierr, &
            use_cached)
        !! Explicit test roots may be nested under test/ or anywhere in the
        !! project. Keep each source once when declared roots overlap.
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        integer, intent(out) :: n_units, ierr
        logical, intent(in), optional :: use_cached
        logical :: cached
        type(scan_unit_t), allocatable :: found(:), merged(:)
        character(len=MAX_PATH) :: root
        integer :: d, i, j, n_found, n_new
        integer(c_long_long) :: device, inode
        logical :: root_exists

        cached = .false.
        if (present(use_cached)) cached = use_cached
        allocate (units(0))
        n_units = 0
        ierr = 0
        do d = 0, config%n_tests
            if (d == 0) then
                if (.not. config%auto_tests) cycle
                root = config%test_dir
                ! An absent automatic test directory means the project has no
                ! automatic tests; only declared test roots must exist.
                call fs_identity(trim(project_dir)//'/'//trim(root), device, inode, &
                    root_exists)
                if (.not. root_exists) cycle
            else
                root = config%tests(d)%source_dir
                do j = 1, d - 1
                    if (trim(config%tests(j)%source_dir) == trim(root)) exit
                end do
                if (j < d) cycle
                if (config%auto_tests) then
                    if (trim(root) == trim(config%test_dir)) cycle
                end if
            end if
            if (cached) then
                call scan_dir_cached(trim(project_dir)//'/'//trim(root), &
                    found, n_found, ierr)
            else
                call scan_dir(trim(project_dir)//'/'//trim(root), found, n_found, ierr)
            end if
            if (ierr /= 0) return
            allocate (merged(n_units + n_found))
            merged(:n_units) = units(:n_units)
            n_new = n_units
            do i = 1, n_found
                do j = 1, n_new
                    if (trim(found(i)%filename) == trim(merged(j)%filename)) exit
                end do
                if (j <= n_new) cycle
                n_new = n_new + 1
                merged(n_new) = found(i)
            end do
            n_units = n_new
            call move_alloc(merged, units)
        end do
    end subroutine scan_project_test_units

    function gfortran_test_source_name(config, test_dir, source) result(name)
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: test_dir, source
        character(len=MAX_PATH) :: name, declared_source
        integer :: i

        name = ''
        do i = 1, config%n_tests
            declared_source = trim(config%project_dir)//'/'// &
                trim(config%tests(i)%source_dir)//'/'//trim(config%tests(i)%main)
            if (trim(source) /= trim(declared_source)) cycle
            name = config%tests(i)%name
            return
        end do
        if (.not. config%auto_tests) return
        if (.not. source_is_in_dir(source, config%project_dir, test_dir)) return
        call file_basename(source, name)
    end function gfortran_test_source_name

    function gfortran_app_source_name(config, source) result(name)
        !! Classify a selected program using the same naming rules as linking.
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: source
        character(len=MAX_PATH) :: name
        character(len=512) :: obj_path

        name = ''
        if (.not. app_program_selected(source, config%project_dir, &
            config%app_dir, config)) return
        call make_obj_path(source, config%project_dir, '', obj_path)
        name = app_binary_name(config, obj_path)
    end function gfortran_app_source_name

    function app_binary_name(config, obj_path) result(name)
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: obj_path
        character(len=MAX_PATH) :: name, manifest_name, object_name
        character(len=MAX_PATH) :: declared, declared_object, object_stem
        logical :: is_example
        integer :: i

        call file_basename(obj_path, object_name)
        do i = 1, config%n_exes
            call join_path(config%project_dir, trim(config%exes(i)%source_dir)// &
                '/'//trim(config%exes(i)%main), declared)
            call make_obj_path(trim(declared), config%project_dir, '', declared_object)
            call file_basename(trim(declared_object), object_stem)
            if (object_stem /= object_name) cycle
            name = config%exes(i)%name
            return
        end do
        do i = 1, config%n_examples
            call join_path(config%project_dir, trim(config%examples(i)%source_dir)// &
                '/'//trim(config%examples(i)%main), declared)
            call make_obj_path(trim(declared), config%project_dir, '', declared_object)
            call file_basename(trim(declared_object), object_stem)
            if (object_stem /= object_name) cycle
            name = config%examples(i)%name
            return
        end do
        is_example = index(trim(object_name), trim(config%example_dir)//'_') == 1
        if (is_example) then
            call app_prog_stem(obj_path, config%example_dir, name)
            call example_file_stem(config, object_name, name)
            manifest_name = manifest_example_name(config, config%example_dir, name)
            if (len_trim(manifest_name) > 0) name = trim(manifest_name)
        else
            call app_prog_stem(obj_path, config%app_dir, name)
            manifest_name = manifest_exe_name(config, config%app_dir, name)
            if (len_trim(manifest_name) > 0) then
                name = trim(manifest_name)
            else if (name == 'main' .and. len_trim(config%name) > 0) then
                name = trim(config%name)
            end if
        end if
    end function app_binary_name

    subroutine example_file_stem(config, object_name, stem)
        !! fpm names an automatic example after its file, however deeply it
        !! is nested: example/fortran/plots/plots.f90 is plots. The object
        !! name flattens the path, so find the source it came from.
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(in) :: object_name
        character(len=*), intent(inout) :: stem
        character(len=MAX_PATH), allocatable :: files(:)
        character(len=MAX_PATH) :: relative
        integer :: n_files, i, j, slash, dot, ierr

        call fs_collect_files(trim(config%project_dir)//'/'//trim(config%example_dir), &
            '', '', '', files, n_files, ierr=ierr)
        if (ierr /= 0) return
        do i = 1, n_files
            relative = files(i)(len_trim(config%project_dir) + 2:)
            do j = 1, len_trim(relative)
                if (relative(j:j) == '/') relative(j:j) = '_'
            end do
            if (trim(relative) /= trim(object_name)) cycle
            slash = index(trim(files(i)), '/', back=.true.)
            relative = files(i)(slash + 1:)
            dot = index(trim(relative), '.', back=.true.)
            if (dot > 1) stem = relative(:dot - 1)
            return
        end do
    end subroutine example_file_stem

    subroutine app_prog_stem(obj_path, app_dir, stem)
        !! Source stem of an app program from its object path. Object names
        !! encode the project-relative source path with '/'->'_' and a trailing
        !! '.o' (e.g. app/main.f90 -> app_main.f90.o). Strip the object suffix,
        !! the .f90/.F90 extension, and the leading "<app_dir>_" prefix so that
        !! app_main.f90.o -> main and app_span_mismatch_sub.f90.o ->
        !! span_mismatch_sub.
        character(len=*), intent(in) :: obj_path, app_dir
        character(len=*), intent(out) :: stem
        character(len=512) :: base
        character(len=128) :: prefix
        integer :: dot, middle, plen

        call file_basename(obj_path, base) ! drops dir and trailing '.o'
        dot = index(trim(base), '.', back=.true.)
        if (dot > 1) base = base(1:dot - 1) ! drop .f90 / .F90
        prefix = trim(app_dir)//'_'
        plen = len_trim(prefix)
        if (len_trim(base) > plen .and. base(1:plen) == trim(prefix)) &
            base = base(plen + 1:)
        ! FPM's conventional nested layout is example/name/name.f90. The
        ! object-path encoding flattens both path components with underscores,
        ! yielding name_name; recover the public source stem when the two
        ! halves are exactly equal.
        middle = (len_trim(base) + 1)/2
        if (middle > 1) then
            if (mod(len_trim(base), 2) == 1) then
                if (base(middle:middle) == '_') then
                    if (base(:middle - 1) == &
                        base(middle + 1:len_trim(base))) &
                        base = base(:middle - 1)
                end if
            end if
        end if
        stem = trim(base)
    end subroutine app_prog_stem

    subroutine compile_test_c_inputs(project_dir, source, obj_dir, config, &
            library_inputs, log_file, inputs, exitcode)
        character(len=*), intent(in) :: project_dir, source, obj_dir, log_file
        type(fpm_config_t), intent(in) :: config
        character(len=512), intent(in) :: library_inputs(:)
        character(len=512), allocatable, intent(out) :: inputs(:)
        integer, intent(out) :: exitcode
        character(len=512), allocatable :: files(:), objects(:)
        character(len=512) :: main_source
        integer :: slash, n_files, n_kept, n_objects, i, j
        logical :: is_main

        ! fpm links non-module helpers below each executable's own directory.
        ! Registered C/C++ mains belong to their executable, never its neighbours.
        slash = index(trim(source), '/', back=.true.)
        call collect_c_family(source(:slash - 1), files, n_files)
        n_kept = 0
        do i = 1, n_files
            is_main = .false.
            do j = 1, config%n_tests
                main_source = trim(project_dir)//'/'// &
                    trim(config%tests(j)%source_dir)//'/'//trim(config%tests(j)%main)
                if (trim(files(i)) == trim(main_source)) is_main = .true.
            end do
            if (is_main) cycle
            n_kept = n_kept + 1
            files(n_kept) = files(i)
        end do
        allocate (objects(0))
        n_objects = 0
        call compile_c_family(files, n_kept, project_dir, project_dir, obj_dir, &
            log_file, objects, n_objects, exitcode, .true.)
        if (exitcode /= 0) return
        allocate (inputs(size(library_inputs) + n_objects))
        inputs(:size(library_inputs)) = library_inputs
        inputs(size(library_inputs) + 1:) = objects(:n_objects)
    end subroutine compile_test_c_inputs

    subroutine compile_tests(project_dir, test_dir, mod_dir, obj_dir, &
            bin_dir, dep_includes, n_dep_includes, &
            dep_objs, n_dep_objs, lib_objs, n_lib_objs, &
            link_libs, n_link_libs, log_file, &
            selected_names, n_selected, include_slow, &
            exitcode, n_compiled, flags, use_cache)
        character(len=*), intent(in) :: project_dir, test_dir, mod_dir
        character(len=*), intent(in) :: obj_dir, bin_dir, log_file
        character(len=512), intent(in) :: dep_includes(:)
        integer, intent(in) :: n_dep_includes
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        character(len=512), intent(in) :: lib_objs(:)
        integer, intent(in) :: n_lib_objs
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link_libs
        character(len=*), intent(in) :: selected_names(:)
        integer, intent(in) :: n_selected
        logical, intent(in) :: include_slow
        integer, intent(out) :: exitcode
        integer, intent(out), optional :: n_compiled
        character(len=*), intent(in), optional :: flags
        logical, intent(in), optional :: use_cache

        type(scan_unit_t), allocatable :: tunits(:)
        type(test_link_inputs_t), allocatable :: test_links(:)
        integer :: n_tests, i, ierr, node_id, n_run, team_size
        type(dag_t) :: dag
        character(len=MAX_PATH), allocatable :: filenames(:)
        logical, allocatable :: is_prog(:), is_test_arr(:)
        integer, allocatable :: topo_order(:)
        integer, allocatable :: run_nodes(:), run_exits(:), run_build_indices(:)
        character(len=512), allocatable :: run_logs(:)
        character(len=512), allocatable :: run_bins(:)
        character(len=HASH_LEN), allocatable :: run_keys(:)
        character(len=MAX_PATH), allocatable :: run_names(:)
        character(len=4096), allocatable :: run_args(:)
        logical, allocatable :: run_compiled(:)
        integer :: n_order
        logical :: has_cycle, restored
        character(len=HASH_LEN) :: run_output_id
        integer :: run_store_ierr
        logical :: allow_cache
        character(len=512) :: obj_path, bin_path
        type(compile_includes_t) :: includes
        type(compile_call_t), allocatable :: compiles(:)
        character(len=MAX_PATH) :: tname
        character(len=MAX_PATH) :: fname_local
        character(len=512) :: log_local
        type(cache_t) :: c, compile_cache
        integer :: cache_ierr, compile_cache_ierr
        character(len=256) :: compiler
        character(len=HASH_LEN), allocatable :: dep_keys(:)
        character(len=HASH_LEN) :: output_key
        character(len=HASH_LEN) :: link_base, link_fixed
        integer :: n_dep, n_test_includes
        character(len=512), allocatable :: test_includes(:)
        character(len=1024) :: test_flags, compile_flags
        integer :: dnode
        type(key_inputs_memo_t) :: key_memo
        character(len=512), allocatable :: helper_objs(:)
        character(len=512), allocatable :: all_lib_objs(:), link_inputs(:)
        integer :: n_helper_objs, n_all_lib, n_link_inputs, n_link_dep_objs
        character(len=512), allocatable :: test_dep_objs(:)
        integer :: n_test_dep_objs
        character(len=512) :: archive_path
        logical :: in_lib
        type(resolved_src_t), allocatable :: devsrcs(:)
        character(len=4096), allocatable :: helper_flags(:)
        integer :: n_dev, d, nud, n_max
        type(scan_unit_t), allocatable :: udev(:)
        type(fpm_config_t), allocatable :: manifest_config

        test_flags = ''
        if (present(flags)) test_flags = flags
        call append_array_temporary_warning_flag(fc_command(), test_flags)
        compile_flags = test_flags
        exitcode = 0
        if (present(n_compiled)) n_compiled = 0
        call fpm_config_allocate(manifest_config)
        call fpm_config_parse(project_dir, manifest_config, ierr)
        if (ierr /= 0) return
        call scan_project_test_units(project_dir, manifest_config, &
            tunits, n_tests, ierr)
        if (ierr /= 0) then
            exitcode = 1
            return
        end if
        if (n_tests == 0) return

        call resolve_dev_dep_srcs(project_dir, devsrcs, n_dev, ierr)
        if (ierr /= 0) then
            exitcode = 1
            return
        end if
        do d = 1, n_dev
            call scan_dir(trim(devsrcs(d)%src_dir), udev, nud, ierr)
            if (ierr /= 0) then
                exitcode = 1
                return
            end if
            call validate_module_naming(manifest_config, udev(:nud), devsrcs, &
                n_dev, exitcode)
            if (exitcode /= 0) return
            call append_module_units(tunits, n_tests, udev, nud)
        end do

        call build_dag_from_units(tunits, n_tests, dag, filenames, is_test_arr, is_prog)
        n_max = size(filenames)
        allocate (topo_order(n_max))
        allocate (run_nodes(n_max), run_exits(n_max), run_logs(n_max))
        allocate (run_build_indices(n_max), run_bins(n_max))
        allocate (run_keys(n_max))
        allocate (run_names(n_max), run_args(n_max))
        allocate (run_compiled(n_max))
        call dag_topo_sort(dag, topo_order, n_order, has_cycle)
        if (has_cycle) then
            write(error_unit, '(a)') 'fo: cyclic Fortran module dependency: '// &
                dag_cycle_path(dag, topo_order, n_order)
            exitcode = 1
            return
        end if
        call compile_includes(project_dir, mod_dir, dep_includes(:n_dep_includes), &
            .true., includes)
        call cache_init(c, cache_ierr)
        call cache_init(compile_cache, compile_cache_ierr, compile=.true.)
        allow_cache = .true.
        if (present(use_cache)) allow_cache = use_cache
        if (.not. allow_cache) then
            cache_ierr = 1
            compile_cache_ierr = 1
        end if
        call detect_compiler(compiler)

        ! Select the test programs to run first, so helper compilation and the
        ! link line are scoped to exactly the tests' dependency closure (as fpm
        ! does) and never pull in an unrelated, possibly broken, test module.
        n_run = 0
        dnode = 0
        if (len_trim(manifest_config%dispatcher) > 0) then
            dnode = dispatcher_node(filenames, is_prog, topo_order, n_order, &
                manifest_config, test_dir)
        end if
        do i = 1, n_order
            node_id = topo_order(i)
            if (len_trim(filenames(node_id)) == 0) cycle
            if (.not. test_source_eligible(filenames(node_id), &
                is_prog(node_id), dnode > 0, .true.)) cycle
            tname = gfortran_test_source_name(manifest_config, test_dir, &
                filenames(node_id))
            if (len_trim(tname) == 0) cycle
            if (.not. include_slow .and. is_slow_test(tname)) cycle
            if (trim(tname) == trim(manifest_config%dispatcher)) then
                if (.not. selected_test(tname, selected_names, n_selected)) cycle
            end if
            if (n_selected > 0 .and. .not. selected_test(tname, selected_names, &
                n_selected)) cycle
            n_run = n_run + 1
            run_nodes(n_run) = node_id
            run_names(n_run) = tname
            run_args(n_run) = manifest_test_args(manifest_config, tname)
            run_bins(n_run) = trim(bin_dir)//'/'//trim(tname)
            if (dnode > 0 .and. &
                tname /= trim(manifest_config%dispatcher) .and. &
                source_has_marker(filenames(node_id), '! fo: dispatcher')) then
                ! Build the dispatcher once and run it with this test's name.
                ! `run_names` keeps the original name, so `fo` still reports
                ! every test by name; pointing the node at the dispatcher is
                ! what stops the library from being recompiled and relinked per
                ! test. Without the remap the link step feeds this test's own
                ! objects to the dispatcher path, one binary per test anyway.
                run_nodes(n_run) = dnode
                run_args(n_run) = tname
                run_bins(n_run) = trim(bin_dir)//'/'//trim(manifest_config%dispatcher)
            end if
            run_build_indices(n_run) = n_run
            do d = 1, n_run - 1
                if (run_nodes(d) /= run_nodes(n_run)) cycle
                run_build_indices(n_run) = d
                exit
            end do
            call make_tmpfile('fo_test_case', run_logs(n_run))
        end do

        ! Test helpers include modules reached through USE and external units
        ! reached without a USE edge. Compile their dependency closures before
        ! the test programs, then fold their objects into the link line.
        allocate (helper_flags(n_max))
        call package_source_flags(filenames, test_flags, manifest_config, &
            devsrcs, n_dev, helper_flags, exitcode)
        if (exitcode /= 0) return
        n_test_includes = n_dep_includes + 1
        allocate (test_includes(n_test_includes))
        test_includes(1) = trim(mod_dir)
        test_includes(2:) = dep_includes(:n_dep_includes)
        call compile_test_helpers(project_dir, obj_dir, tunits(:n_tests), &
            dag, filenames, is_prog, &
            topo_order, n_order, run_nodes, n_run, includes, log_file, &
            helper_objs, n_helper_objs, exitcode, helper_flags, &
            compile_cache, compile_cache_ierr, compiler, mod_dir, &
            dep_includes(:n_dep_includes), test_includes, n_test_includes)
        if (exitcode /= 0) return

        test_dep_objs = dep_objs(:n_dep_objs)
        n_test_dep_objs = n_dep_objs
        ! In the archive, as with fpm: a test that defines a function itself
        ! does not collide with the same one in a helper that it does not use.
        call compile_dep_c_sources(devsrcs, n_dev, project_dir, obj_dir, &
            log_file, helper_objs, n_helper_objs, exitcode)
        if (exitcode /= 0) return

        allocate (all_lib_objs(n_lib_objs + n_helper_objs))
        n_all_lib = n_lib_objs
        all_lib_objs(:n_lib_objs) = lib_objs(:n_lib_objs)
        do i = 1, n_helper_objs
            in_lib = .false.
            do d = 1, n_lib_objs
                if (trim(helper_objs(i)) == trim(lib_objs(d))) then
                    in_lib = .true.
                    exit
                end if
            end do
            if (in_lib) cycle
            n_all_lib = n_all_lib + 1
            all_lib_objs(n_all_lib) = helper_objs(i)
        end do
        link_base = ''
        if (cache_ierr == 0) call link_base_digest(project_dir, all_lib_objs, n_all_lib, &
            test_dep_objs, n_test_dep_objs, link_libs, n_link_libs, link_base)
        allocate (link_inputs(1))
        link_inputs = ''
        n_link_inputs = 0
        n_link_dep_objs = n_test_dep_objs
        archive_path = ''
        if (n_all_lib > 0) then
            ! `link = "shared"` folds the library once into a .so and lets
            ! every test executable link against that, instead of relinking the
            ! whole static archive ~500 times. Measured: a test that links the
            ! archive comes out 15.6 MB and pays the archive scan; the same
            ! test against the .so links in 0.109 s at 2.1 MB, and runs.
            if (manifest_config%link_shared) then
                call shared_library(project_dir, all_lib_objs, n_all_lib, &
                    archive_path, log_file, exitcode, test_dep_objs, n_test_dep_objs, &
                    link_libs, n_link_libs, &
                    with_cxx_runtime(test_flags, all_lib_objs(:n_all_lib), &
                    test_dep_objs(:n_test_dep_objs)), link_base)
                if (is_macos()) n_link_dep_objs = 0
            else
                call archive_objects(project_dir, all_lib_objs, n_all_lib, &
                    archive_path, log_file, exitcode, link_base)
            end if
            if (exitcode /= 0) return
            n_link_inputs = 1
            link_inputs(1) = archive_path
            if (manifest_config%link_shared) then
                ! An executable that links a .so has to find it at run time.
                ! RPATH on the binary means `fo test` needs no exported
                ! LD_LIBRARY_PATH, which the suite runner does not set and
                ! should not have to.
                test_flags = trim(test_flags)//' -Wl,-rpath,'// &
                    trim(project_dir)//'/build/fo/lib'
            end if
        end if

        ! A test object depends on the interfaces the test uses. What the library
        ! does with them belongs to the link and to the verdict.
        allocate (test_links(n_run), compiles(n_run))
        link_fixed = ''
        do i = 1, n_run
            if (run_build_indices(i) /= i) cycle
            node_id = run_nodes(i)
            call compile_test_c_inputs(project_dir, filenames(node_id), obj_dir, &
                manifest_config, link_inputs(:n_link_inputs), log_file, &
                test_links(i)%objects, exitcode)
            if (exitcode /= 0) return
            test_links(i)%flags = with_cxx_runtime( &
                with_cxx_runtime(test_flags, all_lib_objs(:n_all_lib), &
                test_dep_objs(:n_test_dep_objs)), test_links(i)%objects, &
                test_dep_objs(:n_link_dep_objs))
            test_links(i)%digest = link_base
            if (cache_ierr == 0 .and. &
                size(test_links(i)%objects) > n_link_inputs) then
                call link_base_digest(project_dir, test_links(i)%objects, &
                    size(test_links(i)%objects), test_dep_objs, n_link_dep_objs, &
                    link_libs, n_link_libs, test_links(i)%digest)
            end if
            test_links(i)%fixed_digest = ''
            if (cache_ierr == 0 .and. .not. manifest_config%link_shared) then
                if (size(test_links(i)%objects) == n_link_inputs .and. &
                    len_trim(link_fixed) > 0) then
                    test_links(i)%fixed_digest = link_fixed
                else
                    call link_fixed_digest(project_dir, all_lib_objs(:n_all_lib), &
                        test_links(i)%objects(n_link_inputs + 1:), &
                        size(test_links(i)%objects) - n_link_inputs, test_dep_objs, &
                        n_link_dep_objs, link_libs, n_link_libs, &
                        test_links(i)%fixed_digest)
                    if (size(test_links(i)%objects) == n_link_inputs) &
                        link_fixed = test_links(i)%fixed_digest
                end if
            end if
            n_dep = 0
            call add_external_dep_keys(tunits, n_tests, filenames(node_id), &
                test_includes, n_test_includes, &
                dep_keys, n_dep)
            call plan_compile(project_dir, trim(filenames(node_id)), &
                trim(compile_flags), compile_key_flags(compile_flags), includes, &
                dep_includes(:n_dep_includes), key_memo, compiles(i))
            run_keys(i) = ''
            if (compiles(i)%cacheable) run_keys(i) = cache_key_for( &
                filenames(node_id), compiler, compiles(i)%key_text, dep_keys, n_dep, &
                include_dirs=dep_includes(:n_dep_includes))
        end do

        run_exits = 0
        run_compiled = .false.
        call progress_begin('build tests', n_run)
        team_size = max(1, min(n_run, native_jobs()))
        !$omp parallel do if(n_run > 1) num_threads(team_size) schedule(dynamic) &
        !$omp& private(node_id, fname_local, &
        !$omp& obj_path, bin_path, tname, log_local, restored, run_output_id, &
        !$omp& run_store_ierr)
        do i = 1, n_run
            if (run_build_indices(i) /= i) cycle
            node_id = run_nodes(i)
            fname_local = filenames(node_id)
            log_local = run_logs(i)
            call make_obj_path(fname_local, project_dir, obj_dir, obj_path)
            restored = .false.
            if (compile_cache_ierr == 0 .and. len_trim(run_keys(i)) > 0) then
                call cache_restore_action(compile_cache, run_keys(i), &
                    obj_path, mod_dir, restored)
                if (.not. restored .and. remote_cache_enabled()) then
                    call remote_cache_fetch(run_keys(i), obj_path, mod_dir, &
                        fetched=restored)
                    if (restored) call cache_store_action(compile_cache, run_keys(i), &
                        obj_path, mod_dir, NO_MODULE_OUTPUTS, run_output_id, run_store_ierr)
                end if
            end if
            if (.not. restored) then
                call compile_f90(project_dir, compiles(i)%source, obj_path, &
                    compiles(i)%tokens, log_local, run_exits(i), &
                    relocatable=compiles(i)%relocatable)
                run_compiled(i) = run_exits(i) == 0
            end if
            if (run_exits(i) == 0) then
                bin_path = run_bins(i)
                call link_binary(project_dir, obj_path, test_links(i)%objects, &
                    size(test_links(i)%objects), test_dep_objs, n_link_dep_objs, &
                    link_libs, n_link_libs, bin_path, log_local, run_exits(i), &
                    test_links(i)%flags, c, test_links(i)%digest, &
                    compiler_identity=compiler, &
                    fixed_digest=test_links(i)%fixed_digest, &
                    members=all_lib_objs(:n_all_lib))
            end if
        end do
        !$omp end parallel do

        ! All cases sharing a dispatcher wait for its single compile and link.
        ! Compiling into the same object or replacing a running binary in
        ! parallel corrupts the build and can execute another case's main.
        do i = 1, n_run
            if (run_build_indices(i) == i) cycle
            run_exits(i) = run_exits(run_build_indices(i))
        end do
        do i = 1, n_run
            call progress_step()
        end do
        call progress_end()
        if (len_trim(link_base) == 0 .and. len_trim(archive_path) > 0) then
            call remove_ephemeral_link_artifact(archive_path)
        else if (n_link_inputs > 0 .and. n_run > 0) then
            call link_graph_record(project_dir, &
                pack(run_bins(1:n_run), run_exits(1:n_run) == 0), &
                count(run_exits(1:n_run) == 0), link_inputs, n_link_inputs)
        end if


        do i = 1, n_run
            tname = run_names(i)
            if (run_exits(i) /= 0) then
                if (includes%shared) &
                    call append_compile_directory(run_logs(i), project_dir, log_file)
                call append_test_stdout_block(run_logs(i), log_file, tname)
                if (run_exits(i) == 124) then
                    call append_timeout_status(log_file, tname)
                else
                    call append_test_status(log_file, tname, run_exits(i))
                end if
                if (exitcode == 0) exitcode = run_exits(i)
            else
                if (includes%shared) &
                    call append_compile_directory(run_logs(i), project_dir, log_file)
                call append_log_file(trim(run_logs(i)), log_file)
                if (compile_cache_ierr == 0 .and. run_compiled(i) .and. &
                    len_trim(run_keys(i)) > 0) then
                    call make_obj_path(filenames(run_nodes(i)), project_dir, &
                        obj_dir, obj_path)
                    call cache_store_action(compile_cache, run_keys(i), &
                        obj_path, mod_dir, NO_MODULE_OUTPUTS, output_key, &
                        compile_cache_ierr)
                    if (compile_cache_ierr == 0) call remote_cache_put(run_keys(i), &
                        obj_path, mod_dir)
                    if (present(n_compiled)) n_compiled = n_compiled + 1
                end if
            end if
            call delete_tmpfile(run_logs(i))
        end do

    end subroutine compile_tests

    function team_openmp_env() result(extra)
        !! `;OMP_NUM_THREADS=n` for a test running inside a concurrent team;
        !! empty outside one, and when the user exported OMP_NUM_THREADS. Passive
        !! waiting is already the default for every child (fo_c_configure_openmp).
        character(len=:), allocatable :: extra

        call team_openmp_env_into(extra)
    end function team_openmp_env

    subroutine team_openmp_env_into(extra)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: extra

        character(len=32) :: value
        integer :: status

        extra = ''
        if (team_omp_threads < 1) return
        call get_environment_variable('OMP_NUM_THREADS', value, status=status)
        if (status == 0) return
        write (value, '(i0)') team_omp_threads
        extra = ';OMP_NUM_THREADS='//trim(value)
    end subroutine team_openmp_env_into

    subroutine plan_memory_admission(project_dir, config, tests, n_tests)
        !! Each case reserves its last recorded peak (the test index in the
        !! build tree), or test_memory_default_kb without one, against the
        !! budget of test_memory_budget_kb (#364).
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(in) :: config
        type(current_test_t), intent(inout) :: tests(:)
        integer, intent(in) :: n_tests
        type(test_index_t) :: recorded
        integer :: i, k

        memory_budget_kb = test_memory_budget_kb(config)
        memory_in_use_kb = 0
        call test_index_load(trim(project_dir)//'/build', recorded)
        do i = 1, n_tests
            tests(i)%need_kb = test_memory_default_kb()
            if (.not. allocated(recorded%peak_kb)) cycle
            k = test_index_find(recorded, trim(tests(i)%name))
            if (k == 0) cycle
            if (recorded%peak_kb(k) >= 0) tests(i)%need_kb = recorded%peak_kb(k)
        end do
    end subroutine plan_memory_admission

    subroutine admit_memory(need_kb)
        !! Wait until need_kb fits next to the reservations of the running
        !! cases, or nothing else runs.
        integer(8), intent(in) :: need_kb
        logical :: admitted

        if (memory_budget_kb <= 0) return
        do
            !$omp critical (fo_memory_admission)
            admitted = memory_in_use_kb == 0 .or. &
                memory_in_use_kb + need_kb <= memory_budget_kb
            if (admitted) memory_in_use_kb = memory_in_use_kb + need_kb
            !$omp end critical (fo_memory_admission)
            if (admitted) return
            call fs_sleep_ms(20)
        end do
    end subroutine admit_memory

    subroutine release_memory(need_kb)
        integer(8), intent(in) :: need_kb

        if (memory_budget_kb <= 0) return
        !$omp critical (fo_memory_admission)
        memory_in_use_kb = max(0_8, memory_in_use_kb - need_kb)
        !$omp end critical (fo_memory_admission)
    end subroutine release_memory

    subroutine run_test_binary(execution_cwd, bin_path, arg_lines, log_file, &
            config, slow, exitcode, cpu_seconds, case_env, slow_period, &
            slow_after, label, timeout_kind)
        !! Run one test binary under its CPU budget and wall-clock cap (see
        !! fo_test_budget). A timeout returns 124 and appends a line naming the
        !! limit that fired to the test's own log. cpu_seconds is the CPU time
        !! the test used, negative when unknown. case_env: extra per-process
        !! environment (`;`-prefixed assignments) that selects one listed case.
        !! slow_period > 0: a SLOW progress line every slow_period seconds,
        !! and termination (124) after slow_after periods.
        character(len=*), intent(in) :: execution_cwd, bin_path, arg_lines, log_file
        type(fpm_config_t), intent(in) :: config
        logical, intent(in) :: slow
        integer, intent(out) :: exitcode
        real, intent(out), optional :: cpu_seconds
        character(len=*), intent(in), optional :: case_env, label
        integer, intent(in), optional :: slow_period, slow_after
        !! Which limit ended a run that returned 124 (fo_process TIMEOUT_*).
        integer, intent(out), optional :: timeout_kind

        character(len=:), allocatable :: packed, extra_env, team_env, detail
        character(len=512) :: test_tmp
        integer :: n_args, budget, wall_cap, kind, u, ios, period
        real :: cpu_s, wall_s

        packed = ''
        n_args = 0
        call argv_push(packed, n_args, bin_path)
        call argv_push_split_nl(packed, n_args, arg_lines)
        budget = test_budget_seconds(config, slow)
        wall_cap = test_wall_cap_seconds(config, budget)
        period = 0
        if (present(slow_period)) period = slow_period
        if (period > 0) then
            wall_cap = min(wall_cap, period*max(1, slow_after))
            budget = min(budget, wall_cap)
        end if
        extra_env = ''
        if (present(case_env)) extra_env = case_env
        ! A private TMPDIR per run: scratch the test leaves behind, including
        ! logs nested fo commands keep for failures, is removed when the run
        ! passes and kept as evidence when it fails.
        call make_tmpfile('fo-test-tmp', test_tmp)
        call fs_make_dir(trim(test_tmp))
        call team_openmp_env_into(team_env)
        call process_set_memory_limit(test_memory_limit_kb(config))
        if (period > 0 .and. present(label)) then
            call process_run_argv_logged(execution_cwd, packed, n_args, log_file, &
                .true., wall_cap, exitcode, env_extra='TMPDIR='//trim(test_tmp)// &
                team_env//extra_env, cpu_budget_s=budget, &
                timeout_kind=kind, cpu_seconds=cpu_s, wall_seconds=wall_s, &
                slow_period_s=period, slow_label=label)
        else
            call process_run_argv_logged(execution_cwd, packed, n_args, log_file, &
                .true., wall_cap, exitcode, env_extra='TMPDIR='//trim(test_tmp)// &
                team_env//extra_env, &
                cpu_budget_s=budget, timeout_kind=kind, cpu_seconds=cpu_s, &
                wall_seconds=wall_s)
        end if
        if (exitcode == 0) call fs_remove_tree(trim(test_tmp))
        if (present(cpu_seconds)) cpu_seconds = cpu_s
        if (present(timeout_kind)) timeout_kind = kind
        if (exitcode /= 124) return
        open (newunit=u, file=trim(log_file), position='append', &
            status='unknown', action='write', iostat=ios)
        if (ios /= 0) return
        call timeout_detail_into(kind, budget, wall_cap, cpu_s, wall_s, detail)
        write (u, '(a)') 'fo: test killed: '//detail
        close (u)
    end subroutine run_test_binary

    subroutine shared_library(project_dir, objects, n_objects, so_path, &
            log_file, exitcode, dep_objs, n_dep_objs, link_libs, n_link_libs, &
            flags, content_key)
        !! Fold the library objects into one shared object instead of a static
        !! archive, so ~500 test executables link against a single 20 MB `.so`
        !! rather than relinking a ~30 MB archive each - measured 0.109 s and
        !! 2.1 MB per test against the archive's 15.6 MB, and it runs.
        !! The name follows the project directory so nothing here hard-codes
        !! ffc. Objects must be position-independent; if they are not, the
        !! linker says so in the log and this returns an empty path.
        character(len=*), intent(in) :: project_dir, log_file
        character(len=512), intent(in) :: objects(:)
        integer, intent(in) :: n_objects
        character(len=*), intent(out) :: so_path
        integer, intent(out) :: exitcode
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs, n_link_libs
        character(len=128), intent(in) :: link_libs(*)
        character(len=*), intent(in) :: flags
        character(len=*), intent(in), optional :: content_key

        character(len=:), allocatable :: packed
        character(len=512) :: lib_dir, proj, install_name, member
        character(len=6) :: extension
        character(len=4096) :: shared_keys(7)
        character(len=512) :: compiler
        character(len=HASH_LEN) :: shared_key, shared_action
        character(len=1024) :: final_path, owner_dir, stage_so, lld_log
        type(cache_t) :: shared_cache
        integer :: i, n_args, reserve_rc, rename_rc, cache_rc, store_rc
        logical :: exists, valid, use_lld

        so_path = ''
        exitcode = 0
        if (n_objects < 1) return
        use_lld = .false.
        ! The gcc link driver takes -fuse-ld like gfortran; 'gcc' names no dialect.
        if (.not. is_macos()) call select_linker('gfortran', use_lld)

        lib_dir = trim(project_dir)//'/build/fo/lib'
        call fs_make_dir(lib_dir)
        call file_basename(project_dir, proj)
        extension = '.so'
        if (is_macos()) extension = '.dylib'
        final_path = ''
        cache_rc = 1
        if (present(content_key)) then
            if (len_trim(content_key) > 0) then
                shared_key = content_key
                if (is_macos()) then
                    shared_keys(1) = content_key
                    shared_keys(2) = fc_executable_command()
                    shared_keys(3) = flags
                    shared_keys(4) = fc_link_policy_flags()
                    shared_keys(5) = 'darwin-dylib-v1'
                    shared_key = cache_digest(shared_keys, 5)
                end if
                shared_keys(1) = 'fo-shared-2:'//trim(merge('lld', 'ld ', use_lld))
                shared_keys(2) = shared_key
                shared_keys(3) = fc_executable_command()
                shared_keys(4) = flags
                shared_keys(5) = fc_link_policy_flags()
                shared_keys(6) = trim(proj)//trim(extension)
                call detect_compiler(compiler)
                shared_keys(7) = compiler
                shared_action = cache_digest(shared_keys, 7)
                call cache_init(shared_cache, cache_rc)
                final_path = trim(lib_dir)//'/lib'//trim(proj)//'_'// &
                    shared_key(1:min(32, len_trim(shared_key)))//trim(extension)
                inquire (file=trim(final_path), exist=exists)
                if (exists) then
                    valid = .false.
                    if (cache_rc == 0) call cache_binary_matches(shared_cache, &
                        shared_action, final_path, valid)
                    if (valid) call native_image_valid(final_path, valid)
                    if (valid) then
                        so_path = final_path
                        return
                    end if
                end if
            end if
        end if

        ! Keep each linker's output private until it is complete. The marker
        ! directory is exclusively reserved; the hidden sibling output keeps
        ! the library directory on the consumer's existing runtime search path.
        reserve_rc = 1
        do i = 1, 100
            call make_sibling_tmpfile(trim(lib_dir)//'/.fo-shared', owner_dir)
            reserve_rc = fs_mkdir_excl(trim(owner_dir))
            if (reserve_rc /= 0) then
                if (reserve_rc < 0) exit
                cycle
            end if
            stage_so = trim(owner_dir)//trim(extension)
            inquire (file=trim(stage_so), exist=exists)
            if (.not. exists) exit
            call fs_remove_tree(trim(owner_dir))
            reserve_rc = 1
        end do
        if (reserve_rc /= 0) then
            call append_artifact_error(log_file, &
                'fo: could not reserve shared-library staging path')
            exitcode = 1
            so_path = ''
            return
        end if

        n_args = 0
        packed = ''
        if (is_macos()) then
            ! Darwin requires dependency symbols to be resolved in the dylib.
            ! The Fortran driver also supplies the selected compiler runtime.
            if (len_trim(final_path) > 0) then
                call archive_member_name(final_path, member)
            else
                call archive_member_name(stage_so, member)
            end if
            install_name = '@rpath/'//trim(member)
            call make_link_argv(project_dir, objects(1), objects(2:n_objects), &
                n_objects - 1, dep_objs, n_dep_objs, link_libs, n_link_libs, &
                stage_so, trim(flags)//' -dynamiclib', .false., packed, n_args, &
                install_name)
        else
            ! lld links the whole library several times faster than ld.bfd;
            ! a failed lld link falls back to the default linker.
            exitcode = 1
            if (use_lld) then
                call shared_link_argv(.true.)
                call make_tmpfile('fo_lld_shared', lld_log)
                call process_run_argv_logged(project_dir, packed, n_args, lld_log, &
                    .true., build_timeout_seconds(), exitcode)
                call delete_tmpfile(lld_log)
                if (exitcode /= 0) call fs_remove_file(trim(stage_so))
            end if
            if (exitcode /= 0) call shared_link_argv(.false.)
        end if
        if (exitcode /= 0 .or. is_macos()) call process_run_argv_logged(project_dir, &
            packed, n_args, log_file, .true., build_timeout_seconds(), exitcode)
        if (exitcode /= 0) then
            call remove_ephemeral_link_artifact(stage_so)
            so_path = ''
            return
        end if
        call native_image_valid(stage_so, valid)
        if (.not. valid) then
            call append_artifact_error(log_file, &
                'fo: linker output is not a valid shared library')
            call remove_ephemeral_link_artifact(stage_so)
            so_path = ''
            exitcode = 1
            return
        end if
        if (len_trim(final_path) > 0) then
            ! Reuse requires the complete bytes recorded from this private
            ! stage, not merely intact image headers on a mutable public path.
            if (cache_rc == 0) call cache_store_binary(shared_cache, &
                shared_action, stage_so, store_rc)
            rename_rc = fs_rename(trim(stage_so), trim(final_path))
            if (rename_rc /= 0) then
                call append_artifact_error(log_file, &
                    'fo: could not atomically publish shared library')
                call remove_ephemeral_link_artifact(stage_so)
                so_path = ''
                exitcode = 1
                return
            end if
            call fs_remove_tree(trim(owner_dir))
            so_path = final_path
        else
            ! The consumer removes this completed process-owned output after
            ! its links and runs finish.
            so_path = stage_so
        end if

    contains

        subroutine shared_link_argv(with_lld)
            logical, intent(in) :: with_lld
            integer :: k

            n_args = 0
            packed = ''
            call argv_push(packed, n_args, 'gcc')
            call argv_push(packed, n_args, '-shared')
            if (with_lld) call argv_push(packed, n_args, '-fuse-ld=lld')
            call argv_push(packed, n_args, '-Wl,--whole-archive')
            do k = 1, n_objects
                call argv_push(packed, n_args, objects(k))
            end do
            call argv_push(packed, n_args, '-Wl,--no-whole-archive')
            call argv_push(packed, n_args, '-o')
            call argv_push(packed, n_args, stage_so)
            call argv_push_split(packed, n_args, &
                cxx_runtime_flags(objects(:n_objects), dep_objs(:n_dep_objs)))
        end subroutine shared_link_argv
    end subroutine shared_library

    subroutine native_image_valid(path, valid)
        character(len=*), intent(in) :: path
        logical, intent(out) :: valid

        integer(int64) :: file_size
        integer :: u, ios, image_class, image_data, header_bytes
        character(len=4) :: magic
        character(len=64) :: elf_header

        valid = .false.
        if (fs_is_windows()) then
            call pe_image_valid(path, valid)
            return
        end if
        file_size = 0_int64
        inquire (file=trim(path), size=file_size, iostat=ios)
        if (ios /= 0) return
        if (file_size < 4_int64) return
        open (newunit=u, file=trim(path), access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u, pos=1, iostat=ios) magic
        if (is_macos()) then
            close (u)
            call macho_image_valid(path, valid)
        else
            if (ios /= 0) then
                close (u)
                return
            end if
            if (magic /= achar(127)//'ELF') then
                close (u)
                return
            end if
            if (file_size < 16_int64) then
                close (u)
                return
            end if
            header_bytes = int(min(file_size, 64_int64))
            read (u, pos=1, iostat=ios) elf_header(1:header_bytes)
            close (u)
            if (ios /= 0) return
            image_class = iachar(elf_header(5:5))
            image_data = iachar(elf_header(6:6))
            if (image_data /= 1 .and. image_data /= 2) return
            if (image_class == 1) then
                valid = file_size >= 52_int64
            else if (image_class == 2) then
                valid = file_size >= 64_int64
            end if
            if (valid) valid = elf_section_table_fits(elf_header(1:header_bytes), &
                image_class, image_data == 1, file_size)
        end if
    end subroutine native_image_valid

    logical function elf_section_table_fits(header, image_class, little, file_size)
        !! A linked ELF image ends with its section header table. A file cut short
        !! by an interrupted or damaged write loses that table, so its intact ELF
        !! prefix does not make it a complete image.
        character(len=*), intent(in) :: header
        integer, intent(in) :: image_class
        logical, intent(in) :: little
        integer(int64), intent(in) :: file_size
        integer(int64) :: sh_off, sh_num, sh_ent

        if (image_class == 2) then
            sh_off = elf_field(header, 40, 8, little)
            sh_ent = elf_field(header, 58, 2, little)
            sh_num = elf_field(header, 60, 2, little)
        else
            sh_off = elf_field(header, 32, 4, little)
            sh_ent = elf_field(header, 46, 2, little)
            sh_num = elf_field(header, 48, 2, little)
        end if
        elf_section_table_fits = .false.
        if (sh_num < 1_int64 .or. sh_off < 0_int64) return
        elf_section_table_fits = sh_off <= file_size - sh_num*sh_ent
    end function elf_section_table_fits

    integer(int64) function elf_field(bytes, offset, width, little)
        !! Unsigned ELF header field of width bytes at a zero-based offset.
        character(len=*), intent(in) :: bytes
        integer, intent(in) :: offset, width
        logical, intent(in) :: little
        integer :: k, at

        elf_field = 0_int64
        do k = 1, width
            if (little) then
                at = offset + width - k
            else
                at = offset + k - 1
            end if
            elf_field = elf_field*256_int64 + int(iachar(bytes(at + 1:at + 1)), int64)
        end do
    end function elf_field

    subroutine archive_objects(project_dir, objects, n_objects, archive_path, &
            log_file, exitcode, content_key)
        !! The archive of objects: a cached one, the one an earlier
        !! archive_objects_start began for the same content key, or a new one.
        character(len=*), intent(in) :: project_dir, log_file
        character(len=512), intent(in) :: objects(:)
        integer, intent(in) :: n_objects
        character(len=*), intent(out) :: archive_path
        integer, intent(out) :: exitcode
        character(len=*), intent(in), optional :: content_key
        type(archive_job_t) :: job
        character(len=:), allocatable :: key, listed

        key = ''
        if (present(content_key)) key = trim(content_key)
        if (pending_archive%started) then
            call move_archive_job(pending_archive, job)
            call objects_text(objects, n_objects, listed)
            if (job%key == key .and. len(key) > 0 .and. job%objects_text == listed) then
                call archive_finish(job, log_file, archive_path, exitcode)
                return
            end if
            call archive_abandon(job)
        end if
        call archive_begin(project_dir, objects, n_objects, key, log_file, job, &
            archive_path, exitcode)
        if (exitcode /= 0 .or. len_trim(archive_path) > 0) return
        call archive_finish(job, log_file, archive_path, exitcode)
    end subroutine archive_objects

    subroutine archive_objects_start(project_dir, objects, n_objects, content_key)
        !! Start archiving objects in the background; the archive_objects call
        !! with the same objects and key collects it. A cached archive needs
        !! no job.
        character(len=*), intent(in) :: project_dir, content_key
        character(len=512), intent(in) :: objects(:)
        integer, intent(in) :: n_objects
        character(len=512) :: archive_path
        integer :: exitcode

        if (pending_archive%started) call archive_abandon(pending_archive)
        if (len_trim(content_key) == 0) return
        call archive_begin(project_dir, objects, n_objects, trim(content_key), '', &
            pending_archive, archive_path, exitcode)
        if (exitcode /= 0 .or. len_trim(archive_path) > 0) &
            pending_archive%started = .false.
    end subroutine archive_objects_start

    subroutine objects_text(objects, n_objects, text)
        !! A compile task starts the archive, and gfortran keeps the length of a
        !! deferred-length function result in a static of the caller.
        character(len=512), intent(in) :: objects(:)
        integer, intent(in) :: n_objects
        character(len=:), allocatable, intent(out) :: text
        integer :: i

        text = ''
        do i = 1, n_objects
            text = text//trim(objects(i))//achar(10)
        end do
    end subroutine objects_text

    subroutine move_archive_job(from, to)
        type(archive_job_t), intent(inout) :: from
        type(archive_job_t), intent(out) :: to

        to = from
        from%started = .false.
        from%pid = 0
    end subroutine move_archive_job

    subroutine archive_abandon(job)
        !! Wait for an unwanted job and remove its staging directory.
        type(archive_job_t), intent(inout) :: job
        integer :: exitcode

        if (.not. job%started) return
        call archive_wait(job, exitcode)
        call fs_remove_tree(job%stage_dir)
        call delete_tmpfile(job%ar_log)
        job%started = .false.
    end subroutine archive_abandon

    subroutine archive_wait(job, exitcode)
        !! The exit status of the job's ar, cancelled after the build timeout.
        type(archive_job_t), intent(in) :: job
        integer, intent(out) :: exitcode
        integer(int64) :: start, now, rate
        integer :: pause_ms, cancel_status
        logical :: done

        call system_clock(start, rate)
        pause_ms = 1
        do
            call process_poll_pid(job%pid, done, exitcode)
            if (done) return
            call system_clock(now)
            if (now - start > int(build_timeout_seconds(), int64)*rate) then
                call process_cancel_pid(job%pid, cancel_status)
                exitcode = 124
                return
            end if
            call fs_sleep_ms(pause_ms)
            pause_ms = min(2*pause_ms, 20)
        end do
    end subroutine archive_wait

    subroutine archive_begin(project_dir, objects, n_objects, content_key, log_file, &
            job, archive_path, exitcode)
        !! A cached archive in archive_path, or a started ar job.
        character(len=*), intent(in) :: project_dir, content_key, log_file
        character(len=512), intent(in) :: objects(:)
        integer, intent(in) :: n_objects
        type(archive_job_t), intent(out) :: job
        character(len=*), intent(out) :: archive_path
        integer, intent(out) :: exitcode

        character(len=:), allocatable :: packed
        character(len=512) :: archive_dir
        character(len=1024) :: stage_dir, ar_log
        integer :: i, n_args, reserve_rc
        logical :: exists, members_ok
        character(len=512) :: archive_key_parts(3)

        archive_path = ''
        exitcode = 0
        job%key = content_key
        call objects_text(objects, n_objects, job%objects_text)
        job%n_objects = n_objects
        allocate (job%objects(n_objects))
        job%objects = objects(:n_objects)
        if (n_objects < 1) return
        archive_dir = trim(project_dir)//'/build/fo/lib'
        call fs_make_dir(archive_dir)
        job%final_path = ''
        job%cache_rc = 1
        job%archive_action = ''
        if (len(content_key) > 0) then
            job%final_path = trim(archive_dir)//'/objects_'// &
                content_key(1:min(32, len(content_key)))//'.a'
            archive_key_parts(1) = 'fo-archive-2:'//ARCHIVE_ENVIRONMENT
            archive_key_parts(2) = content_key
            archive_key_parts(3) = compiler_tool_key('ar')
            job%archive_action = cache_digest(archive_key_parts, 3)
            call cache_init(job%archive_cache, job%cache_rc)
            inquire (file=job%final_path, exist=exists)
            if (exists) then
                members_ok = .false.
                if (job%cache_rc == 0) then
                    ! The complete artifact digest must match a receipt from
                    ! a validated private stage for this object-vector/tool
                    ! action. Avoid spawning ar once for every member.
                    call cache_binary_matches(job%archive_cache, job%archive_action, &
                        job%final_path, members_ok)
                else
                    members_ok = fs_archive_matches(job%final_path, &
                        objects(:n_objects))
                end if
                if (members_ok) then
                    archive_path = job%final_path
                    return
                end if
            end if
        end if

        ! Reserve an exclusive sibling directory so concurrent builders write
        ! separate archives. The stage is on the destination filesystem, making
        ! publication by rename atomic.
        reserve_rc = 1
        do i = 1, 100
            call make_sibling_tmpfile(trim(archive_dir)//'/.fo-archive', stage_dir)
            reserve_rc = fs_mkdir_excl(trim(stage_dir))
            if (reserve_rc == 0) exit
            if (reserve_rc < 0) exit
        end do
        if (reserve_rc /= 0) then
            if (len(log_file) > 0) call append_artifact_error(log_file, &
                'fo: could not reserve archive staging directory')
            exitcode = 1
            return
        end if
        job%stage_dir = trim(stage_dir)
        job%stage_archive = trim(stage_dir)//'/archive.tmp.a'
        job%ready_archive = trim(stage_dir)//'/archive.a'
        call make_tmpfile('fo_archive', ar_log)
        job%ar_log = trim(ar_log)
        n_args = 0
        call argv_push(packed, n_args, 'ar')
        call argv_push(packed, n_args, 'rcs')
        call argv_push(packed, n_args, job%stage_archive)
        do i = 1, n_objects
            call argv_push(packed, n_args, objects(i))
        end do
        call process_start_argv_logged(project_dir, packed, n_args, job%ar_log, &
            job%pid, exitcode, env_extra=ARCHIVE_ENVIRONMENT)
        if (exitcode /= 0) then
            call fs_remove_tree(job%stage_dir)
            call delete_tmpfile(job%ar_log)
            return
        end if
        job%started = .true.
    end subroutine archive_begin

    subroutine archive_finish(job, log_file, archive_path, exitcode)
        !! Wait for the ar job, validate and record its archive, and publish it.
        type(archive_job_t), intent(inout) :: job
        character(len=*), intent(in) :: log_file
        character(len=*), intent(out) :: archive_path
        integer, intent(out) :: exitcode

        integer :: rename_rc, store_rc
        logical :: members_ok
        character(len=1024) :: store_msg

        archive_path = ''
        call archive_wait(job, exitcode)
        job%started = .false.
        if (len_trim(log_file) > 0) call append_log_file(job%ar_log, log_file)
        call delete_tmpfile(job%ar_log)
        if (exitcode /= 0) then
            call fs_remove_tree(job%stage_dir)
            return
        end if
        members_ok = fs_archive_matches(job%stage_archive, job%objects(:job%n_objects))
        if (.not. members_ok) then
            if (len_trim(log_file) > 0) call append_artifact_error(log_file, &
                'fo: archiver output does not contain the expected object members')
            call fs_remove_tree(job%stage_dir)
            exitcode = 1
            return
        end if
        if (job%cache_rc == 0) then
            ! Record only this producer's private bytes: a peer may replace the
            ! public pathname immediately after an independent validation.
            call cache_store_binary(job%archive_cache, job%archive_action, &
                job%stage_archive, store_rc)
            if (store_rc /= 0) then
                write (store_msg, '(a,i0,a)') 'fo: could not record validated '// &
                    'archive action (store status ', store_rc, ') in cache '// &
                    trim(job%archive_cache%root_dir)
                if (len_trim(log_file) > 0) call append_artifact_error(log_file, trim(store_msg))
                call fs_remove_tree(job%stage_dir)
                exitcode = 1
                return
            end if
        end if
        rename_rc = fs_rename(job%stage_archive, job%ready_archive)
        if (rename_rc /= 0) then
            if (len_trim(log_file) > 0) call append_artifact_error(log_file, 'fo: could not publish staged archive')
            call fs_remove_tree(job%stage_dir)
            exitcode = 1
            return
        end if
        if (len(job%final_path) > 0) then
            rename_rc = fs_rename(job%ready_archive, job%final_path)
            if (rename_rc /= 0) then
                if (len_trim(log_file) > 0) call append_artifact_error(log_file, &
                    'fo: could not publish cached archive')
                call fs_remove_tree(job%stage_dir)
                exitcode = 1
                return
            end if
            call fs_remove_tree(job%stage_dir)
            archive_path = job%final_path
        else
            ! The caller links this completed process-owned archive and removes
            ! its staging directory after the link finishes.
            archive_path = job%ready_archive
        end if
    end subroutine archive_finish

    subroutine archive_member_name(path, member)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: member

        integer :: i, n, slash

        member = ''
        n = len_trim(path)
        slash = 0
        do i = 1, n
            if (path(i:i) == '/') slash = i
        end do
        if (slash < n) then
            member = path(slash + 1:n)
        else if (slash == 0) then
            member = path(1:n)
        end if
    end subroutine archive_member_name

    subroutine append_artifact_error(log_file, message)
        character(len=*), intent(in) :: log_file, message
        integer :: u, ios

        if (len_trim(log_file) == 0) return
        open (newunit=u, file=trim(log_file), position='append', status='unknown', &
            action='write', iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') trim(message)
        close (u)
    end subroutine append_artifact_error

    subroutine remove_ephemeral_link_artifact(artifact_path)
        character(len=*), intent(in) :: artifact_path

        character(len=1024) :: parent_dir, stage_dir, base
        integer :: slash, name_start, n

        if (len_trim(artifact_path) == 0) return
        call fs_remove_file(artifact_path)
        slash = index(trim(artifact_path), '/', back=.true.)
        if (slash <= 1) return
        parent_dir = artifact_path(:slash - 1)
        if (index(trim(parent_dir), '/.fo-archive.tmp-') > 0) then
            call fs_remove_tree(trim(parent_dir))
            return
        end if
        name_start = slash + 1
        base = artifact_path(name_start:len_trim(artifact_path))
        if (index(trim(base), '.fo-shared.tmp-') /= 1) return
        n = len_trim(base)
        if (n > len('.dylib')) then
            if (base(n - len('.dylib') + 1:n) == '.dylib') then
                stage_dir = trim(parent_dir)//'/'//base(:n - len('.dylib'))
                call fs_remove_tree(trim(stage_dir))
                return
            end if
        end if
        if (n > len('.so')) then
            if (base(n - len('.so') + 1:n) == '.so') then
                stage_dir = trim(parent_dir)//'/'//base(:n - len('.so'))
                call fs_remove_tree(trim(stage_dir))
            end if
        end if
    end subroutine remove_ephemeral_link_artifact

    subroutine compile_test_helpers(project_dir, obj_dir, units, dag, &
            filenames, is_prog, &
            topo_order, n_order, run_nodes, n_run, includes, log_file, &
            helper_objs, n_helper_objs, exitcode, source_flags, &
            compile_cache, compile_cache_ierr, compiler, mod_dir, dep_includes, &
            module_dirs, n_module_dirs)
        !! USE edges identify module helpers. External procedures and block data
        !! have no USE edge from their callers, so retain them conservatively,
        !! including mixed module/external files and their module dependencies.
        !! Unrelated pure module helpers stay outside the selected closure.
        !! A dispatcher pulls in hundreds of helpers on every `fo test`, so
        !! each is a cached action keyed like a test program and the
        !! independent helpers of one dependency level compile in parallel.
        character(len=*), intent(in) :: project_dir, obj_dir, log_file
        type(scan_unit_t), intent(in) :: units(:)
        type(dag_t), intent(in) :: dag
        character(len=MAX_PATH), intent(in) :: filenames(:)
        logical, intent(in) :: is_prog(:)
        integer, intent(in) :: topo_order(:), n_order, run_nodes(:), n_run
        type(compile_includes_t), intent(in) :: includes
        character(len=*), intent(in) :: source_flags(:)
        character(len=512), allocatable, intent(inout) :: helper_objs(:)
        integer, intent(out) :: n_helper_objs
        integer, intent(out) :: exitcode
        type(cache_t), intent(in) :: compile_cache
        integer, intent(in) :: compile_cache_ierr
        character(len=*), intent(in) :: compiler, mod_dir
        character(len=512), intent(in) :: dep_includes(:)
        character(len=512), intent(in) :: module_dirs(:)
        integer, intent(in) :: n_module_dirs

        integer :: i, j, k, node_id, n_levels, lvl, n_level, n_dep, team_size
        integer :: cache_ierr
        character(len=512) :: obj_path
        character(len=HASH_LEN) :: output_key
        character(len=HASH_LEN), allocatable :: dep_keys(:)
        logical, allocatable :: needed(:)
        integer, allocatable :: levels(:), level_nodes(:), level_exits(:)
        character(len=HASH_LEN), allocatable :: level_keys(:)
        character(len=512), allocatable :: level_logs(:)
        logical, allocatable :: level_hit(:), smod_ok(:)
        type(source_interfaces_t), allocatable :: interfaces(:)
        type(compile_call_t), allocatable :: compiles(:)
        type(key_inputs_memo_t) :: key_memo

        n_helper_objs = 0
        call reserve(helper_objs, 0)
        exitcode = 0
        if (n_run == 0) return
        allocate (needed(dag%n_nodes))
        needed = .false.
        do i = 1, n_run
            call mark_reachable(dag, run_nodes(i), needed)
        end do
        do i = 1, size(units)
            if (units(i)%is_program) cycle
            if (file_defines_program(units(i)%filename)) cycle
            if (.not. units(i)%has_other_units) then
                if (source_defines_module(units(i)%filename)) cycle
            end if
            node_id = dag_find_source_provider(units, size(units), dag, &
                units(i)%module_name)
            if (node_id == 0) cycle
            needed(node_id) = .true.
            call mark_reachable(dag, node_id, needed)
        end do
        do i = 1, n_order
            node_id = topo_order(i)
            if (len_trim(filenames(node_id)) == 0) needed(node_id) = .false.
            if (is_prog(node_id)) needed(node_id) = .false.
            ! A module beside a test program shares that program's object, which
            ! defines main; the program links it directly, never as a helper.
            if (needed(node_id)) then
                if (file_defines_program(filenames(node_id))) needed(node_id) = .false.
            end if
        end do

        allocate (levels(max(1, n_order)))
        call dag_levels(dag, topo_order, n_order, levels, n_levels)
        allocate (level_nodes(n_order), level_exits(n_order), level_keys(n_order))
        allocate (level_logs(n_order), level_hit(n_order), smod_ok(n_order))
        allocate (interfaces(n_order), compiles(n_order))
        do lvl = 0, n_levels - 1
            n_level = 0
            ! Keys need the interfaces of the previous levels' helpers, and
            ! the key text helpers are not safe inside a parallel region.
            do i = 1, n_order
                node_id = topo_order(i)
                if (levels(i) /= lvl .or. .not. needed(node_id)) cycle
                n_level = n_level + 1
                level_nodes(n_level) = node_id
                level_keys(n_level) = ''
                level_hit(n_level) = .false.
                level_exits(n_level) = 0
                call make_tmpfile('fo_helper_compile', level_logs(n_level))
                call source_module_names(units, size(units), filenames(node_id), &
                    interfaces(n_level)%modules)
                call source_smod_names(filenames(node_id), &
                    interfaces(n_level)%submodules, smod_ok(n_level))
                call plan_compile(project_dir, trim(filenames(node_id)), &
                    trim(source_flags(node_id)), &
                    compile_key_flags(trim(source_flags(node_id))), includes, &
                    dep_includes, key_memo, compiles(n_level))
                if (compile_cache_ierr /= 0 .or. .not. smod_ok(n_level)) cycle
                if (.not. compiles(n_level)%cacheable) cycle
                n_dep = 0
                call add_external_dep_keys(units, size(units), filenames(node_id), &
                    module_dirs, n_module_dirs, dep_keys, n_dep)
                level_keys(n_level) = cache_key_for(filenames(node_id), compiler, &
                    compiles(n_level)%key_text, dep_keys, n_dep, &
                    include_dirs=dep_includes)
            end do
            if (n_level == 0) cycle

            team_size = max(1, min(n_level, native_jobs()))
            !$omp parallel do if(n_level > 1) num_threads(team_size) &
            !$omp schedule(dynamic, 1) private(node_id, obj_path, k)
            do j = 1, n_level
                node_id = level_nodes(j)
                call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
                if (len_trim(level_keys(j)) > 0) then
                    call cache_restore_action(compile_cache, level_keys(j), &
                        obj_path, mod_dir, level_hit(j), &
                        required_mod_names=interfaces(j)%modules, &
                        required_smod_names=interfaces(j)%submodules)
                end if
                if (.not. level_hit(j)) then
                    do k = 1, size(interfaces(j)%submodules)
                        call fs_remove_file(trim(mod_dir)//'/'// &
                            trim(interfaces(j)%submodules(k))//'.smod')
                    end do
                    call compile_f90(project_dir, compiles(j)%source, obj_path, &
                        compiles(j)%tokens, level_logs(j), level_exits(j), &
                        relocatable=compiles(j)%relocatable)
                end if
            end do
            !$omp end parallel do

            do j = 1, n_level
                node_id = level_nodes(j)
                call make_obj_path(filenames(node_id), project_dir, obj_dir, obj_path)
                if (level_exits(j) /= 0) then
                    ! A launch from a crowded OpenMP region can fail
                    ! transiently; a real diagnostic fails again.
                    call truncate_file(trim(level_logs(j)))
                    call compile_f90(project_dir, compiles(j)%source, obj_path, &
                        compiles(j)%tokens, level_logs(j), level_exits(j), &
                        relocatable=compiles(j)%relocatable)
                end if
                if (includes%shared) &
                    call append_compile_directory(level_logs(j), project_dir, log_file)
                call append_log_file(trim(level_logs(j)), log_file)
                call delete_tmpfile(level_logs(j))
                if (level_exits(j) /= 0) then
                    if (exitcode == 0) exitcode = level_exits(j)
                    cycle
                end if
                if (.not. level_hit(j) .and. len_trim(level_keys(j)) > 0) then
                    call cache_store_action(compile_cache, level_keys(j), obj_path, &
                        mod_dir, interfaces(j)%modules, output_key, cache_ierr, &
                        smod_names=interfaces(j)%submodules)
                end if
                n_helper_objs = n_helper_objs + 1
                call reserve(helper_objs, n_helper_objs)
                helper_objs(n_helper_objs) = obj_path
            end do
            if (exitcode /= 0) return
        end do

    contains

        logical function file_defines_program(filename) result(found)
            character(len=*), intent(in) :: filename
            integer :: j

            found = .false.
            do j = 1, n_order
                if (.not. is_prog(topo_order(j))) cycle
                if (trim(filenames(topo_order(j))) /= trim(filename)) cycle
                found = .true.
                return
            end do
        end function file_defines_program

    end subroutine compile_test_helpers

    recursive subroutine mark_reachable(dag, node_id, needed)
        !! Mark every node reachable from node_id along dependency edges
        !! (edges point node -> dependency), so the caller can scope work to a
        !! test program's transitive dependency closure.
        type(dag_t), intent(in) :: dag
        integer, intent(in) :: node_id
        logical, intent(inout) :: needed(:)
        integer :: j, dep_id

        if (node_id <= 0 .or. node_id > dag%n_nodes) return
        do j = 1, dag%nodes(node_id)%n_edges
            dep_id = dag%nodes(node_id)%edges(j)
            if (dep_id <= 0 .or. dep_id > dag%n_nodes) cycle
            if (needed(dep_id)) cycle
            needed(dep_id) = .true.
            call mark_reachable(dag, dep_id, needed)
        end do
    end subroutine mark_reachable

    subroutine append_flaky_status(log_file, test_name)
        !! Report a test that failed under parallel execution but passed on an
        !! isolated rerun: a likely parallel-execution race. Named so the user
        !! can fix it (usually a shared /tmp path or global state between tests).
        character(len=*), intent(in) :: log_file, test_name
        integer :: u, ios

        open (newunit=u, file=trim(log_file), position='append', &
            status='old', iostat=ios)
        if (ios /= 0) return
        write (u, '(a,a,a)') 'fo: FLAKY test ', trim(test_name), &
            ': failed in parallel, passed on isolated rerun -- a '// &
            'test-parallelism race that MUST be fixed in code (a shared /tmp '// &
            'path or global state between tests). Make every path the test '// &
            'creates process-unique. Tests always run on all cores in parallel.'
        close (u)
    end subroutine append_flaky_status

    subroutine write_test_result_line(log_file, name, status, exit_str, secs)
        character(len=*), intent(in) :: log_file, name, status, exit_str
        real, intent(in) :: secs

        integer :: u, ios
        character(len=16) :: secs_str

        write (secs_str, '(F8.2)') secs
        open (newunit=u, file=trim(log_file), position='append', &
            status='old', iostat=ios)
        if (ios /= 0) return
        write (u, '(a,a,a,a,a,a,a,a)') 'TEST_RESULT ', trim(name), ' ', &
            trim(status), ' ', trim(exit_str), ' ', trim(secs_str)
        close (u)
    end subroutine write_test_result_line

    subroutine write_test_cost_line(log_file, test)
        !! `TEST_COST name cpu_ms peak_rss_kb write_bytes` (-1 = unknown),
        !! right after the case's TEST_RESULT line (#364).
        character(len=*), intent(in) :: log_file
        type(current_test_t), intent(in) :: test
        integer :: u, ios
        integer(8) :: cpu_ms

        cpu_ms = -1
        if (test%cpu_secs >= 0.0) cpu_ms = nint(test%cpu_secs*1000.0, 8)
        open (newunit=u, file=trim(log_file), position='append', status='old', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a,3(1x,i0))') 'TEST_COST '//trim(test%name), cpu_ms, &
            test%peak_kb, test%write_bytes
        close (u)
    end subroutine write_test_cost_line

    integer function build_timeout_seconds() result(t)
        !! Per-invocation wall clock for a single compile or link. A hung
        !! compiler is killed at this deadline (exit 124) instead of stalling
        !! the whole build; tune with FO_BUILD_TIMEOUT.
        character(len=32) :: buf
        integer :: status, iostat

        t = 600
        call get_environment_variable('FO_BUILD_TIMEOUT', buf, status=status)
        if (status /= 0 .or. len_trim(buf) == 0) return
        read (buf, *, iostat=iostat) t
        if (iostat /= 0 .or. t < 1) t = 600
    end function build_timeout_seconds

    subroutine append_build_hang_hint(log_file, what, timeout_s)
        !! Note a compile/link that hit the wall clock and was killed, so the
        !! 124 exit reads as a hang rather than a silent build failure.
        character(len=*), intent(in) :: log_file, what
        integer, intent(in) :: timeout_s
        integer :: u, ios
        character(len=32) :: tbuf

        write (tbuf, '(i0)') timeout_s
        open (newunit=u, file=trim(log_file), position='append', action='write', &
            status='unknown', iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') 'fo: '//trim(what)//' exceeded FO_BUILD_TIMEOUT='// &
            trim(tbuf)//'s and was killed (treated as a hang).'
        write (u, '(a)') 'fo: raise FO_BUILD_TIMEOUT if this step is legitimately slow.'
        close (u)
    end subroutine append_build_hang_hint

    integer function test_warn_seconds(timeout_s) result(w)
        integer, intent(in) :: timeout_s
        character(len=32) :: buf
        integer :: status, iostat

        w = 30
        call get_environment_variable('FO_TEST_WARN', buf, status=status)
        if (status == 0 .and. len_trim(buf) > 0) then
            read (buf, *, iostat=iostat) w
            if (iostat /= 0 .or. w < 1) w = 30
        end if
        if (w > timeout_s) w = timeout_s
    end function test_warn_seconds

    subroutine append_timeout_status(log_file, test_name)
        !! The test's own log already names the limit that fired
        !! (run_test_binary); this line says what to do about it.
        character(len=*), intent(in) :: log_file, test_name

        integer :: u, ios

        open (newunit=u, file=trim(log_file), position='append', &
            status='old', iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') 'fo: test target '//trim(test_name)// &
            ' timed out and was killed; fix the hang, name it *_slow, or raise '// &
            'the CPU budget (FO_TEST_TIMEOUT or [extra.fo] test-timeout)'
        close (u)
    end subroutine append_timeout_status

    subroutine append_test_status(log_file, test_name, status)
        character(len=*), intent(in) :: log_file, test_name
        integer, intent(in) :: status

        integer :: u, ios

        open (newunit=u, file=trim(log_file), position='append', &
            status='old', iostat=ios)
        if (ios /= 0) return
        ! Shell-style 128+signal exit codes mean the test crashed, not that it
        ! returned a normal failure. Name the signal so the report and hint can
        ! point at a memory bug / stack overflow instead of "make it faster".
        if (status > 128) then
            write (u, '(a,a,a,i0,a,a,a)') 'fo: test target ', trim(test_name), &
                ' returned exit code ', status, ' (crashed: ', &
                trim(signal_name(status - 128)), ')'
        else
            write (u, '(a,a,a,i0)') 'fo: test target ', trim(test_name), &
                ' returned exit code ', status
        end if
        close (u)
    end subroutine append_test_status

    pure function signal_name(sig) result(name)
        integer, intent(in) :: sig
        character(len=16) :: name
        select case (sig)
        case (11); name = 'SIGSEGV'
        case (6);  name = 'SIGABRT'
        case (8);  name = 'SIGFPE'
        case (4);  name = 'SIGILL'
        case (10); name = 'SIGBUS'
        case (7);  name = 'SIGBUS'
        case default
            write (name, '(a,i0)') 'signal ', sig
        end select
    end function signal_name

    logical function selected_test(name, selected_names, n_selected) result(found)
        character(len=*), intent(in) :: name
        character(len=*), intent(in) :: selected_names(:)
        integer, intent(in) :: n_selected
        integer :: i

        found = .false.
        do i = 1, n_selected
            ! `exe::case` selects the executable; the runner filters its cases.
            if (trim(name) == trim(selected_exe(selected_names(i)))) then
                found = .true.
                return
            end if
        end do
    end function selected_test

    function selected_exe(selected) result(exe)
        !! The executable part of a selected name, which may be `exe::case`.
        character(len=*), intent(in) :: selected
        character(len=:), allocatable :: exe
        integer :: p

        p = index(selected, CASE_SEP)
        if (p > 1) then
            exe = trim(selected(1:p - 1))
        else
            exe = trim(selected)
        end if
    end function selected_exe

    subroutine collect_current_lib_objs(project_dir, config, obj_dir, dep_includes, &
            n_dep_includes, dep_objs, n_dep_objs, lib_objs, n_lib_objs)
        character(len=*), intent(in) :: project_dir, obj_dir
        type(fpm_config_t), intent(in) :: config
        character(len=512), intent(in) :: dep_includes(:)
        integer, intent(in) :: n_dep_includes
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        character(len=512), allocatable, intent(inout) :: lib_objs(:)
        integer, intent(out) :: n_lib_objs

        type(scan_unit_t), allocatable :: units(:), all_units(:)
        type(resolved_src_t), allocatable :: deps(:)
        type(dag_t) :: dag
        character(len=MAX_PATH), allocatable :: filenames(:)
        logical, allocatable :: is_prog(:), is_test_arr(:)
        integer, allocatable :: topo_order(:)
        character(len=512), allocatable :: cfiles(:)
        integer :: n_units, n_all, ierr, i, node_id, n_order, n_deps
        integer :: ic, n_cfiles, d
        logical :: has_cycle
        character(len=512) :: obj_path, c_line

        n_lib_objs = 0
        call reserve(lib_objs, 0)
        n_deps = 0
        call scan_dir(trim(project_dir)//'/'//trim(config%source_dir), units, &
            n_units, ierr)
        n_all = 0
        allocate (all_units(n_units))
        if (ierr == 0) then
            do i = 1, n_units
                n_all = n_all + 1
                all_units(n_all) = units(i)
            end do
        end if
        call add_dep_sources(project_dir, all_units, n_all, deps, n_deps)

        if (n_all > 0) then
            call build_dag_from_units(all_units, n_all, dag, filenames, &
                is_test_arr, is_prog)
            allocate (topo_order(dag%n_nodes))
            call dag_topo_sort(dag, topo_order, n_order, has_cycle)
            do i = 1, n_order
                node_id = topo_order(i)
                if (len_trim(filenames(node_id)) == 0) cycle
                if (is_test_arr(node_id)) cycle
                if (is_prog(node_id)) cycle
                call make_obj_path(filenames(node_id), project_dir, obj_dir, &
                    obj_path)
                call append_current_lib_obj(obj_path, lib_objs, n_lib_objs)
            end do
            deallocate (filenames, is_prog, is_test_arr, topo_order)
        end if

        call collect_c_family(trim(project_dir)//'/'//trim(config%source_dir), &
            cfiles, n_cfiles)
        do ic = 1, n_cfiles
            c_line = cfiles(ic)
            if (len_trim(c_line) == 0) cycle
            call make_obj_path(trim(c_line), project_dir, obj_dir, obj_path)
            call append_current_lib_obj(obj_path, lib_objs, n_lib_objs)
        end do
        do d = 1, n_deps
            call collect_c_family(trim(deps(d)%src_dir), cfiles, n_cfiles)
            do ic = 1, n_cfiles
                c_line = cfiles(ic)
                if (len_trim(c_line) == 0) cycle
                call make_obj_path(trim(c_line), project_dir, obj_dir, obj_path)
                call append_current_lib_obj(obj_path, lib_objs, n_lib_objs)
            end do
        end do
        deallocate (cfiles, units, all_units)
    end subroutine collect_current_lib_objs

    subroutine append_current_lib_obj(obj_path, lib_objs, n_lib_objs)
        character(len=*), intent(in) :: obj_path
        character(len=512), allocatable, intent(inout) :: lib_objs(:)
        integer, intent(inout) :: n_lib_objs

        integer :: i

        if (len_trim(obj_path) == 0) return
        do i = 1, n_lib_objs
            if (trim(lib_objs(i)) == trim(obj_path)) return
        end do
        n_lib_objs = n_lib_objs + 1
        call reserve(lib_objs, n_lib_objs)
        lib_objs(n_lib_objs) = trim(obj_path)
    end subroutine append_current_lib_obj

    logical function source_is_in_dir(source_path, project_dir, relative_dir)
        character(len=*), intent(in) :: source_path, project_dir, relative_dir
        character(len=MAX_PATH) :: prefix
        integer :: n

        prefix = trim(project_dir)//'/'//trim(relative_dir)//'/'
        n = len_trim(prefix)
        source_is_in_dir = len_trim(source_path) >= n .and. &
            source_path(1:n) == prefix(1:n)
    end function source_is_in_dir

    subroutine hash_lib_objs(lib_objs, n_lib_objs, combined)
        !! Combine per-object content hashes into one key that represents the
        !! linked library implementation a test binary depends on, so a cached
        !! test result is invalidated when any library object changes.
        character(len=512), intent(in) :: lib_objs(:)
        integer, intent(in) :: n_lib_objs
        character(len=HASH_LEN), intent(out) :: combined
        character(len=:), allocatable :: text
        character(len=HASH_LEN) :: h
        integer :: i

        combined = ''
        if (n_lib_objs <= 0) return
        text = ''
        do i = 1, n_lib_objs
            call hash_mod_file(lib_objs(i), h)
            text = text//trim(h)//' '//trim(lib_objs(i))//new_line('a')
        end do
        combined = text_content_key(text)
    end subroutine hash_lib_objs

    recursive subroutine make_obj_path(source_path, project_dir, obj_dir, obj_path)
        character(len=*), intent(in) :: source_path, project_dir, obj_dir
        character(len=*), intent(out) :: obj_path

        character(len=512) :: rel
        integer :: i, plen
        logical :: in_project

        plen = len_trim(project_dir)
        in_project = .false.
        if (len_trim(source_path) > plen + 1) then
            if (source_path(1:plen) == project_dir) &
                in_project = source_path(plen + 1:plen + 1) == '/'
        end if
        if (in_project) then
            rel = source_path(plen + 2:)
        else
            ! External absolute paths can exceed a filesystem component's limit.
            ! Keep project-relative names decodable for app/example targets.
            rel = source_path
            if (fs_path_is_absolute(source_path)) then
                rel = 'external_'//cache_digest([source_path], 1)
                ! Link runtime selection still needs the source language.
                if (is_cxx_source(source_path)) rel = trim(rel)//'.cpp'
            end if
        end if
        do i = 1, len_trim(rel)
            if (rel(i:i) == '/') rel(i:i) = '_'
        end do
        obj_path = trim(obj_dir)//'/'//trim(rel)//'.o'
    end subroutine make_obj_path

    recursive function fc_command() result(cmd)
        !! Fortran compiler: $FO_FC if set, else gfortran. Lets a host opt into
        !! a different compiler (e.g. flang to dodge a gfortran codegen bug)
        !! without editing the project.
        character(len=:), allocatable :: cmd

        call fc_command_into(cmd)
    end function fc_command

    recursive subroutine fc_command_into(cmd)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: cmd
        cmd = trim(selected_compiler_command())
    end subroutine fc_command_into

    function fc_executable_command() result(cmd)
        character(len=:), allocatable :: cmd

        call fc_executable_command_into(cmd)
    end function fc_executable_command

    subroutine fc_executable_command_into(cmd)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: cmd

        call fc_command_into(cmd)
        if (len_trim(detected_fc_path) > 0) cmd = trim(detected_fc_path)
    end subroutine fc_executable_command_into

    subroutine resolve_fc_executable(command)
        character(len=*), intent(in) :: command
        logical :: found

        detected_fc_path = ''
        call fs_find_executable(command, detected_fc_path, found)
        detected_fc_is_executable = found
        if (.not. found) detected_fc_path = command
    end subroutine resolve_fc_executable

    subroutine append_fc_command(packed, n_args)
        character(len=:), allocatable, intent(inout) :: packed
        integer, intent(inout) :: n_args
        character(len=:), allocatable :: command

        if (detected_fc_is_executable) then
            call argv_push(packed, n_args, trim(detected_fc_path))
        else
            call fc_executable_command_into(command)
            call argv_push_split(packed, n_args, command)
        end if
    end subroutine append_fc_command

    recursive logical function fc_is_flang()
        !! True when the selected compiler is LLVM flang. Drives flag dialect:
        !! flang rejects gfortran-only flags and spells the module-output dir
        !! differently.
        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: command

        call fc_command_into(command)
        dialect = compiler_dialect(command)
        fc_is_flang = dialect%is_flang()
    end function fc_is_flang

    recursive function fc_policy_flags() result(flags)
        !! Compiler-appropriate baseline compile flags. gfortran needs the long
        !! free-form line length; flang has no line limit and rejects that flag.
        !! -fopenmp is added per project via the fpm openmp metapackage in
        !! merge_flags, not here.
        character(len=:), allocatable :: flags

        call fc_policy_flags_into(flags)
    end function fc_policy_flags

    recursive subroutine fc_policy_flags_into(flags)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: flags

        type(compiler_dialect_t) :: dialect
        character(len=512) :: diet_flag, split_flags
        character(len=:), allocatable :: command, flag

        call fc_command_into(command)
        dialect = compiler_dialect(command)
        call dialect%base_flags_into(flags)
        ! Debug-info diet: the default build emits no DWARF, so 500 test
        ! binaries stop each carrying their own copy of it. A caller that asked
        ! for debug info (`--debug`, `--asan`, `-g`) keeps it.
        call dialect%debug_info_diet_flag_into(build_request_flags, flag)
        diet_flag = ''
        if (allocated(flag)) diet_flag = flag
        if (len_trim(diet_flag) > 0) flags = trim(flags)//' '//trim(diet_flag)
        ! Section splitting pairs with `--gc-sections` in fc_link_policy_flags.
        ! A sanitizer build skips both: its instrumentation lives in
        ! constructor tables that section garbage collection can collect.
        call dialect%sections_split_flags_into(build_request_flags, flag)
        split_flags = ''
        if (allocated(flag)) split_flags = flag
        if (len_trim(split_flags) > 0) then
            if (compiler_supports_section_splitting(command, &
                trim(split_flags))) flags = trim(flags)//' '//trim(split_flags)
        end if
        call append_pipe_flag(command, flags)
    end subroutine fc_policy_flags_into

    function fc_link_policy_flags() result(flags)
        !! Link-side half of the section-split policy; it reads the same module
        !! state as `fc_policy_flags`, so compile and link cannot disagree about
        !! whether garbage collection is on.
        character(len=:), allocatable :: flags

        call fc_link_policy_flags_into(flags)
    end function fc_link_policy_flags

    subroutine fc_link_policy_flags_into(flags)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: flags

        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: command, split

        call fc_command_into(command)
        dialect = compiler_dialect(command)
        call dialect%gc_sections_link_flag_into(build_request_flags, flags)
        if (.not. allocated(flags)) flags = ''
        if (len_trim(flags) > 0) then
            call dialect%sections_split_flags_into(build_request_flags, split)
            if (.not. allocated(split)) split = ''
            if (.not. compiler_supports_section_splitting(command, split)) then
                flags = ''
            else if (is_macos()) then
                flags = '-Wl,-dead_strip'
            end if
        end if
    end subroutine fc_link_policy_flags_into

    recursive function fc_base_flags() result(flags)
        character(len=:), allocatable :: flags

        call fc_base_flags_into(flags)
    end function fc_base_flags

    recursive subroutine fc_base_flags_into(flags)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=:), allocatable, intent(out) :: flags
        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: command, free_form
        call fc_command_into(command)
        dialect = compiler_dialect(command)
        call fc_policy_flags_into(flags)
        ! Source form is a package choice. In particular, "default" must let
        ! the compiler choose by extension instead of retaining -Mfree/-free.
        call dialect%translate_flag_into('-ffree-form', free_form)
        call remove_manifest_flag(flags, free_form)
    end subroutine fc_base_flags_into

    recursive function request_key_flags(flags) result(key_flags)
        character(len=*), intent(in) :: flags
        character(len=:), allocatable :: key_flags

        key_flags = 'manifest-policy:package-v3'//new_line('a')// &
            'compiler-policy:'//trim(fc_policy_flags())//new_line('a')// &
            'request-flags:'//trim(flags)
    end function request_key_flags

    recursive function compile_key_flags(flags) result(key_flags)
        character(len=*), intent(in) :: flags
        character(len=:), allocatable :: key_flags

        key_flags = 'manifest-policy:package-v3'//new_line('a')// &
            'compiler-baseline:'//trim(fc_base_flags())//new_line('a')// &
            'project-flags:'//trim(flags)
        if (native_cpu_flags(key_flags)) key_flags = key_flags//new_line('a')// &
            'host-cpu:'//host_cpu_key()
        if (len(compiler_environment_key()) > 0) key_flags = key_flags// &
            new_line('a')//'compiler-environment:'//compiler_environment_key()
    end function compile_key_flags

    pure logical function native_cpu_flags(flags) result(native)
        !! -march=native, -mtune=native or -mcpu=native: the object depends
        !! on the CPU of the compiling host.
        character(len=*), intent(in) :: flags

        native = index(flags, '=native') > 0
    end function native_cpu_flags

    function host_cpu_key() result(key)
        character(len=HASH_LEN) :: key

        call text_digest(host_cpu_identity(), key)
    end function host_cpu_key

    function environment_key(names) result(key)
        !! Digest of the set variables among names, blank when none is set.
        character(len=*), intent(in) :: names(:)
        character(len=:), allocatable :: key, text, value
        character(len=HASH_LEN) :: digest
        integer :: i, length, status

        text = ''
        do i = 1, size(names)
            call get_environment_variable(trim(names(i)), length=length, status=status)
            if (status /= 0 .or. length <= 0) cycle
            allocate (character(len=length) :: value)
            call get_environment_variable(trim(names(i)), value)
            text = text//trim(names(i))//'='//value//new_line('a')
            deallocate (value)
        end do
        key = ''
        if (len(text) == 0) return
        call text_digest(text, digest)
        key = digest
    end function environment_key

    function compiler_environment_key() result(key)
        !! Variables that change what gfortran writes for the same command:
        !! where the driver finds the compiler proper, and the deployment
        !! target on macOS.
        character(len=:), allocatable :: key

        key = environment_key([character(len=24) :: 'COMPILER_PATH', &
            'GCC_EXEC_PREFIX', 'MACOSX_DEPLOYMENT_TARGET'])
    end function compiler_environment_key

    function stamp_mode(flags) result(mode)
        !! What a build tree must also agree on to be up to date, put before
        !! the flags of its stamp: the relocatable mode, whose objects differ,
        !! the variables above and the include search path of the
        !! environment, and with flags for the CPU of this host that CPU.
        character(len=*), intent(in) :: flags
        character(len=:), allocatable :: mode, environment
        character(len=HASH_LEN) :: cpu

        mode = ''
        if (cache_relocatable(.true.)) mode = 'relocatable:'
        environment = environment_key([character(len=24) :: 'COMPILER_PATH', &
            'GCC_EXEC_PREFIX', 'MACOSX_DEPLOYMENT_TARGET', 'CPATH', 'C_INCLUDE_PATH'])
        if (len(environment) > 0) mode = mode//'environment-'//environment(:16)//':'
        if (native_cpu_flags(flags)) then
            cpu = host_cpu_key()
            mode = mode//'host-cpu-'//cpu(:16)//':'
        end if
    end function stamp_mode

    function source_compile_context(source, cwd, tokens) result(context)
        ! Preprocessing and debug records can observe both paths even when
        ! source and include contents are identical in another project.
        character(len=*), intent(in) :: source, cwd, tokens
        character(len=HASH_LEN) :: context, token_key
        character(len=MAX_PATH) :: parts(4)

        parts(1) = 'fo-source-context-v2'
        parts(2) = source
        parts(3) = cwd
        call text_digest(tokens, token_key)
        parts(4) = token_key
        context = cache_digest(parts, size(parts))
    end function source_compile_context

    function relocatable_compile_context(source_argument, tokens) result(context)
        !! Location-free counterpart of source_compile_context: the source as
        !! passed to the compiler and the command tokens as executed, both
        !! relative to the project root, and no working directory.
        character(len=*), intent(in) :: source_argument, tokens
        character(len=HASH_LEN) :: context, token_key
        character(len=MAX_PATH) :: parts(3)

        parts(1) = 'fo-source-context-v3-relocatable'
        parts(2) = source_argument
        call text_digest(tokens, token_key)
        parts(3) = token_key
        context = cache_digest(parts, size(parts))
    end function relocatable_compile_context

    pure logical function location_free_compile(flags, tokens, source_argument, &
            root) result(location_free)
        !! True when a gfortran compile run in root with these arguments gives
        !! the same result in any other root: nothing names the root, and no
        !! option records the working directory, writes an output the cache
        !! does not hold, or reads a file the key does not cover by content.
        !! flags are the blank-separated baseline and project flags, tokens
        !! the newline-separated module and include options fo generates.
        character(len=*), intent(in) :: flags, tokens, source_argument, root
        !! `--`: the long spellings, among them --include-directory=DIR.
        character(len=*), parameter :: bound(*) = [character(len=28) :: &
            '--', '-coverage', '-fprofile', '-ftest-coverage', &
            '-fpath-coverage', '-fcondition-coverage', &
            '-fbranch-probabilities', '-fauto-profile', '-flto', '-foffload', &
            '-gsplit-dwarf', '-fworking-directory', '-fdump', '-save-temps', &
            '-frecord-gcc-switches', '-fcallgraph-info', '-fstack-usage', &
            '-fsave-optimization-record', '-fopt-info', '-fdiagnostics-format', &
            '-fdiagnostics-add-output', '-fdiagnostics-set-output', &
            '-fcompare-debug', '-aux-info', '-d', &
            '-I', '-i', '-J', '-B', '-M', '-o', '-specs', &
            '-fplugin', '-fpre-include', '-fintrinsic-modules-path', &
            '-wrapper', '-Wp,', '-Wa,', '-Xpreprocessor', '-Xassembler']
        integer :: i, start, n, k, n_root

        location_free = .false.
        n_root = len_trim(root)
        if (n_root == 0) return
        ! The compiler is started with PWD=root, in fo's KEY=VALUE;... form.
        if (scan(root(:n_root), ';'//achar(10)) > 0) return
        if (index(tokens, root(:n_root)) > 0) return
        if (index(source_argument, root(:n_root)) > 0) return
        if (index(flags, root(:n_root)) > 0) return
        n = len_trim(flags)
        start = 0
        do i = 1, n + 1
            if (i <= n) then
                if (flags(i:i) /= ' ') then
                    if (start == 0) start = i
                    cycle
                end if
            end if
            if (start == 0) cycle
            ! A word that is no option is a file or an option's argument.
            if (flags(start:start) /= '-') return
            do k = 1, size(bound)
                if (index(flags(start:i - 1), trim(bound(k))) == 1) return
            end do
            start = 0
        end do
        location_free = .true.
    end function location_free_compile

    subroutine make_includes_flag(mod_dir, dep_includes, n_dep_includes, flag)
        character(len=*), intent(in) :: mod_dir
        character(len=512), intent(in) :: dep_includes(:)
        integer, intent(in) :: n_dep_includes
        character(len=:), allocatable, intent(out) :: flag

        integer :: i
        type(compiler_dialect_t) :: dialect

        ! Newline-separated argv tokens with raw, unquoted paths. compile_f90
        ! splits this on newlines so each -I/-J path stays one whole token even
        ! when it contains spaces; shell quoting must not be applied, or quotes
        ! would land literally in the path and the .mod would not be found.
        dialect = compiler_dialect(fc_command())
        flag = dialect%module_flags(mod_dir)
        do i = 1, n_dep_includes
            flag = trim(flag)//char(10)//'-I'//char(10)//trim(dep_includes(i))
        end do
    end subroutine make_includes_flag

    recursive function with_user_flags(includes_nl, flags) result(combined)
        !! Append space-separated user flags onto the newline-separated include
        !! token list as their own newline tokens, so the whole string stays
        !! newline-delimited and -I/-J paths containing spaces survive the split
        !! in compile_f90.
        character(len=*), intent(in) :: includes_nl, flags
        character(len=:), allocatable :: combined
        integer :: i, start, n

        combined = trim(includes_nl)
        n = len_trim(flags)
        start = 0
        do i = 1, n
            if (flags(i:i) == ' ') then
                if (start > 0) then
                    combined = combined//char(10)//flags(start:i - 1)
                    start = 0
                end if
            else if (start == 0) then
                start = i
            end if
        end do
        if (start > 0) combined = combined//char(10)//flags(start:n)
    end function with_user_flags

    subroutine detect_compiler(compiler)
        character(len=*), intent(out) :: compiler

        character(len=256) :: line
        character(len=512) :: tmpfile, command
        character(len=:), allocatable :: packed, selected
        integer :: u, iostat, n_args, exitcode
        logical :: memo_hit
        character(len=HASH_LEN) :: tool_keys(4), tool_key

        call fc_command_into(selected)
        command = selected
        call resolve_fc_executable(command)
        tool_keys(1) = compiler_tool_key(command)
        tool_keys(2) = compiler_tool_key('gcc')
        tool_keys(3) = compiler_tool_key('g++')
        tool_keys(4) = driver_preinclude_key(tool_keys(1))
        if (len_trim(tool_keys(4)) > 0) then
            tool_key = cache_digest(tool_keys, 4)
        else
            tool_key = cache_digest(tool_keys, 3)
        end if
        if (trim(command) == trim(detected_fc) .and. &
            len_trim(detected_compiler) > 0 .and. tool_key == detected_tool_key) then
            compiler = detected_compiler
            return
        end if
        compiler = command
        call compiler_memo_load(command, compiler, memo_hit)
        if (memo_hit) then
            compiler = 'tool-sha256:'//tool_key//' '//trim(compiler)
            detected_fc = command
            detected_compiler = compiler
            detected_tool_key = tool_key
            return
        end if
        call make_tmpfile('fo_compiler_version', tmpfile)
        n_args = 0
        call append_fc_command(packed, n_args)
        call argv_push(packed, n_args, '--version')
        call process_run_argv_logged('', packed, n_args, trim(tmpfile), &
            .false., 30, exitcode)

        open (newunit=u, file=tmpfile, status='old', iostat=iostat)
        if (iostat == 0) then
            read (u, '(a)', iostat=iostat) line
            if (iostat == 0 .and. len_trim(line) > 0) compiler = trim(line)
            close (u)
        end if
        call delete_tmpfile(tmpfile)
        call compiler_memo_save(command, compiler)
        compiler = 'tool-sha256:'//tool_key//' '//trim(compiler)
        detected_fc = command
        detected_compiler = compiler
        detected_tool_key = tool_key
    end subroutine detect_compiler

    function driver_preinclude_key(driver) result(key)
        !! Path and content of the header the gfortran driver passes to the
        !! compiler proper with -fpre-include, blank when it passes none. On
        !! glibc systems it is /usr/include/finclude/math-vector-fortran.h,
        !! whose SIMD declarations decide whether loops call libmvec: the
        !! same driver compiles other objects on a host with another C
        !! library. The driver is asked once per process and driver.
        character(len=HASH_LEN), intent(in) :: driver
        character(len=HASH_LEN) :: key, content
        character(len=512) :: parts(3)
        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: packed, text, line, fc
        character(len=MAX_PATH) :: log_file
        character(len=*), parameter :: option = '-fpre-include='
        integer :: n_args, exitcode, ierr, start, finish
        logical :: memo_hit

        key = ''
        if (driver /= preinclude_driver) then
            preinclude_path = ''
            call preinclude_memo(driver, preinclude_path, memo_hit, .false.)
            call fc_command_into(fc)
            dialect = compiler_dialect(fc)
            if (.not. memo_hit .and. dialect%kind == COMPILER_GFORTRAN) then
                n_args = 0
                call append_fc_command(packed, n_args)
                call argv_push_split(packed, n_args, '-### -x f95 -c /dev/null -o /dev/null')
                call make_tmpfile('fo_driver_commands', log_file)
                call process_run_argv_logged('', packed, n_args, log_file, .false., 30, &
                    exitcode, env_extra='LC_ALL=C')
                text = ''
                if (exitcode == 0) call read_text_file_alloc(trim(log_file), text, ierr)
                call delete_tmpfile(log_file)
                ! The command of the compiler proper; its last such option
                ! is the one it uses.
                finish = index(text, 'f951')
                if (finish > 0) then
                    line = text(finish:)
                    if (index(line, new_line('a')) > 0) &
                        line = line(:index(line, new_line('a')) - 1)
                    start = index(line, option, back=.true.)
                    if (start > 0) then
                        start = start + len(option)
                        finish = scan(line(start:), '"'' ')
                        if (finish == 0) finish = len(line) - start + 2
                        preinclude_path = line(start:start + finish - 2)
                    end if
                end if
                if (exitcode == 0) &
                    call preinclude_memo(driver, preinclude_path, memo_hit, .true.)
            end if
            preinclude_driver = driver
        end if
        if (len_trim(preinclude_path) == 0) return
        call cache_file_digest(trim(preinclude_path), content)
        parts(1) = 'driver-pre-include'
        parts(2) = preinclude_path
        parts(3) = content
        key = cache_digest(parts, size(parts))
    end function driver_preinclude_key

    subroutine preinclude_memo(driver, path, hit, store)
        !! The driver's pre-include header across processes: the driver key
        !! already names the compiler file, so its answer never goes stale.
        !! The memo holds the path on one line, '-' for none.
        use fo_cache, only: cache_root
        character(len=*), intent(in) :: driver
        character(len=*), intent(inout) :: path
        logical, intent(out) :: hit
        logical, intent(in) :: store
        character(len=MAX_PATH) :: root, memo
        character(len=MAX_PATH) :: text
        integer :: unit, ios

        hit = .false.
        call cache_root(root)
        memo = trim(root)//'/compiler/preinclude-'//trim(driver)
        if (store) then
            call fs_make_dir(trim(root)//'/compiler')
            open (newunit=unit, file=trim(memo), status='replace', action='write', &
                iostat=ios)
            if (ios /= 0) return
            if (len_trim(path) == 0) then
                write (unit, '(a)') '-'
            else
                write (unit, '(a)') trim(path)
            end if
            close (unit)
            return
        end if
        open (newunit=unit, file=trim(memo), status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) text
        close (unit)
        if (ios /= 0 .or. len_trim(text) == 0) return
        path = ''
        if (trim(text) /= '-') path = trim(text)
        hit = .true.
    end subroutine preinclude_memo

    function compiler_tool_key(command) result(key)
        !! Capture Fo's explicit compiler drivers, without recursing into host tools.
        character(len=*), intent(in) :: command
        character(len=HASH_LEN) :: key, executable_key
        character(len=512) :: executable, program, parts(3)
        integer :: space
        logical :: found

        program = adjustl(command)
        space = index(trim(program), ' ')
        if (space > 0) program = program(:space - 1)
        call fs_find_executable(trim(command), executable, found)
        if (.not. found) call fs_find_executable(trim(program), executable, found)
        executable_key = ''
        if (found) call cache_file_digest(trim(executable), executable_key)
        parts(1) = command
        parts(2) = executable
        parts(3) = executable_key
        key = cache_digest(parts, size(parts))
    end function compiler_tool_key

    recursive subroutine compile_f90(project_dir, source, objfile, includes_flag, log_file, &
            exitcode, exact_flags, compiler, relocatable)
        character(len=*), intent(in) :: project_dir, source, objfile, includes_flag
        character(len=*), intent(in) :: log_file
        integer, intent(out) :: exitcode
        logical, intent(in), optional :: exact_flags
        character(len=*), intent(in), optional :: compiler
        !! source and includes_flag are already relative to project_dir;
        !! the object is passed relative too, and PWD names project_dir
        !! as the debug prefix map spells it.
        logical, intent(in), optional :: relocatable
        character(len=:), allocatable :: packed, base_flags, environment, relative
        integer :: n_args, n_removed
        logical :: relative_output

        relative_output = .false.
        if (present(relocatable)) relative_output = relocatable
        environment = ''
        if (relative_output) environment = 'PWD='//trim(project_dir)

        ! Build an argv vector and spawn via the async-signal-safe argv runner
        ! (fork+execve, no /bin/sh): it is safe inside the OpenMP parallel
        ! compile/test loops, where system()/fork from a multithreaded process
        ! corrupts libgomp, and it is quote-proof, unlike a shell command line.
        !$omp critical (fo_compile_command)
        n_args = 0
        if (present(compiler)) then
            if (len(compiler) > 0) then
                call argv_push(packed, n_args, compiler)
            else
                call append_fc_command(packed, n_args)
            end if
        else
            call append_fc_command(packed, n_args)
        end if
        call argv_push(packed, n_args, '-c')
        if (present(exact_flags)) then
            if (.not. exact_flags) then
                call fc_base_flags_into(base_flags)
                call argv_push_split(packed, n_args, base_flags)
            end if
        else
            call fc_base_flags_into(base_flags)
            call argv_push_split(packed, n_args, base_flags)
        end if
        call argv_push_split_nl(packed, n_args, includes_flag)
        call argv_push(packed, n_args, '-o')
        if (relative_output) then
            call project_relative_into(objfile, project_dir, relative)
            call argv_push(packed, n_args, relative)
        else
            call argv_push(packed, n_args, objfile)
        end if
        call argv_push(packed, n_args, source)
        !$omp end critical (fo_compile_command)

        ! A successful process must produce this action's output; an old object
        ! cannot establish that the compiler actually compiled the new source.
        call clear_compiler_object(objfile, log_file, exitcode)
        if (exitcode /= 0) return
        call process_run_argv_logged(project_dir, packed, n_args, log_file, &
            .true., build_timeout_seconds(), exitcode, env_extra=environment)
        if (exitcode == 124) call append_build_hang_hint(log_file, &
            'compile of '//trim(source), build_timeout_seconds())
        call validate_compiler_object(objfile, source, log_file, exitcode)
        if (exitcode == 0) return
        if (.not. looks_like_stale_mod_failure(log_file)) return

        call clean_root_build_artifacts(project_dir, n_removed)
        call append_stale_mod_hint(log_file, n_removed)

        call clear_compiler_object(objfile, log_file, exitcode)
        if (exitcode /= 0) return
        call process_run_argv_logged(project_dir, packed, n_args, log_file, &
            .true., build_timeout_seconds(), exitcode, env_extra=environment)
        if (exitcode == 124) call append_build_hang_hint(log_file, &
            'compile of '//trim(source), build_timeout_seconds())
        call validate_compiler_object(objfile, source, log_file, exitcode)
    end subroutine compile_f90

    subroutine clear_compiler_object(objfile, log_file, exitcode)
        character(len=*), intent(in) :: objfile, log_file
        integer, intent(out) :: exitcode
        integer :: unit, ios
        logical :: exists

        call fs_remove_file(objfile)
        inquire (file=trim(objfile), exist=exists)
        exitcode = 0
        if (.not. exists) return
        exitcode = 1
        open (newunit=unit, file=trim(log_file), position='append', &
            status='unknown', action='write', iostat=ios)
        if (ios /= 0) return
        write (unit, '(a)') 'fo: cannot remove previous compiler object: '//trim(objfile)
        close (unit)
    end subroutine clear_compiler_object

    subroutine validate_compiler_object(objfile, source, log_file, exitcode)
        character(len=*), intent(in) :: objfile, source, log_file
        integer, intent(inout) :: exitcode
        integer(int64) :: bytes
        integer :: unit, ios
        logical :: exists
        character(len=:), allocatable :: command

        if (exitcode /= 0) return
        inquire (file=trim(objfile), exist=exists, size=bytes, iostat=ios)
        if (ios == 0) then
            if (exists) then
                if (bytes > 0) return
            end if
        end if
        exitcode = 1
        call fs_remove_file(objfile)
        open (newunit=unit, file=trim(log_file), position='append', &
            status='unknown', action='write', iostat=ios)
        if (ios /= 0) return
        write (unit, '(a)') 'fo: compiler produced no nonempty object: '//trim(objfile)
        call fc_executable_command_into(command)
        write (unit, '(a)') 'fo: compiler: '//command
        write (unit, '(a)') 'fo: source: '//trim(source)
        close (unit)
    end subroutine validate_compiler_object

    logical function looks_like_stale_mod_failure(log_file) result(matches)
        character(len=*), intent(in) :: log_file

        character(len=8192) :: text

        call read_text_file(log_file, text)
        matches = index(text, 'is not a GNU Fortran module file') > 0 .or. &
            index(text, 'created by a different version of GNU Fortran') > 0 .or. &
            index(text, 'Cannot open module file') > 0 .or. &
            index(text, 'Fatal Error: Cannot read module file') > 0
    end function looks_like_stale_mod_failure

    subroutine append_stale_mod_hint(log_file, n_removed)
        character(len=*), intent(in) :: log_file
        integer, intent(in) :: n_removed

        integer :: u, ios

        open (newunit=u, file=trim(log_file), status='old', position='append', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') 'fo: possible stale root build artifacts detected.'
        write (u, '(a)') 'fo: .mod/.smod/.o files in the project root can shadow build/fo/mod.'
        write (u, '(a)') 'fo: VS Code Modern Fortran linting can create these files; set ' // &
            'fortran.linter.modOutput outside the project root.'
        if (n_removed > 0) then
            write (u, '(a,i0,a)') 'fo: removed ', n_removed, &
                ' root build artifacts and retried once.'
            write (error_unit, '(a,i0,a)') 'fo: removed ', n_removed, &
                ' stale root .mod, .smod, and .o build artifacts; retried once'
        else
            write (u, '(a)') 'fo: no root build artifacts were found to clean.'
            write (error_unit, '(a)') &
                'fo: stale-module-like failure; root artifacts may already be clean'
        end if
        write (error_unit, '(a)') &
            'fo: VS Code Modern Fortran users: set fortran.linter.modOutput outside the project root'
        close (u)
    end subroutine append_stale_mod_hint

    subroutine collect_c_family(root, items, n_items)
        !! Collect C and C++ sources under root into one list. A project that
        !! binds a C++ library needs a shim compiled by a C++ compiler; keeping
        !! the two extensions in one list means every call site that already
        !! handled .c handles .cpp without a second loop.
        character(len=*), intent(in) :: root
        character(len=512), allocatable, intent(inout) :: items(:)
        integer, intent(out) :: n_items

        character(len=512), allocatable :: cxx(:)
        integer :: n_cxx

        call fs_collect_files(root, '', '.c', '', items, n_items)
        call fs_collect_files(root, '', '.cpp', '', cxx, n_cxx)
        call reserve(items, n_items + n_cxx)
        items(n_items + 1:n_items + n_cxx) = cxx(:n_cxx)
        n_items = n_items + n_cxx
    end subroutine collect_c_family

    logical function is_cxx_source(path) result(is_cxx)
        !! True for a C++ source, which must go to the C++ driver: g++ finds the
        !! C++ standard headers and links the C++ runtime, gcc does neither.
        character(len=*), intent(in) :: path
        integer :: n
        n = len_trim(path)
        is_cxx = .false.
        if (n >= 4) is_cxx = path(n - 3:n) == '.cpp'
    end function is_cxx_source

    function with_cxx_runtime(flags, objects, dependencies) result(combined)
        character(len=*), intent(in) :: flags, objects(:), dependencies(:)
        character(len=:), allocatable :: combined, runtime

        combined = trim(flags)
        runtime = cxx_runtime_flags(objects, dependencies)
        if (len(runtime) == 0) return
        if (index(' '//trim(flags)//' ', ' '//runtime//' ') > 0) return
        combined = trim(flags)//' '//runtime
    end function with_cxx_runtime

    function cxx_runtime_flags(objects, dependencies) result(flags)
        character(len=*), intent(in) :: objects(:), dependencies(:)
        character(len=:), allocatable :: flags, packed, macros
        character(len=HASH_LEN) :: tool
        character(len=512) :: log_file, source_file
        integer :: i, n, n_args, exitcode, ierr, unit
        logical :: needed

        flags = ''
        needed = .false.
        do i = 1, size(objects)
            n = len_trim(objects(i))
            if (n >= 6) needed = needed .or. objects(i)(n - 5:n) == '.cpp.o'
        end do
        do i = 1, size(dependencies)
            n = len_trim(dependencies(i))
            if (n >= 6) needed = needed .or. dependencies(i)(n - 5:n) == '.cpp.o'
        end do
        if (.not. needed) return
        tool = compiler_tool_key('g++')
        if (tool /= cxx_runtime_tool) then
            ! Compiler headers identify the ABI before parallel link workers start.
            cxx_runtime = ''
            call make_tmpfile('fo_cxx_source', source_file)
            open (newunit=unit, file=trim(source_file), status='new', &
                action='write', iostat=ierr)
            if (ierr /= 0) return
            close (unit)
            n_args = 0
            call argv_push(packed, n_args, 'g++')
            call argv_push_split(packed, n_args, &
                '-std=c++17 -dM -E -x c++ -include cstddef')
            call argv_push(packed, n_args, trim(source_file))
            call make_tmpfile('fo_cxx_runtime', log_file)
            call process_run_argv_logged('', packed, n_args, log_file, &
                .false., 30, exitcode)
            macros = ''
            if (exitcode == 0) call read_text_file_alloc(log_file, macros, ierr)
            call delete_tmpfile(log_file)
            call delete_tmpfile(source_file)
            if (index(macros, '#define _LIBCPP_VERSION ') > 0) then
                cxx_runtime = '-lc++'
            else if (index(macros, '#define __GLIBCXX__ ') > 0) then
                cxx_runtime = '-lstdc++'
            end if
            cxx_runtime_tool = tool
        end if
        flags = trim(cxx_runtime)
    end function cxx_runtime_flags

    subroutine compile_c_family(sources, n_sources, package_dir, project_dir, obj_dir, &
            log_file, objects, n_objects, exitcode, include_dev_deps)
        !! Compile the C and C++ sources of one package in parallel and append
        !! their objects. An object on disk stays when its command, its source
        !! and the headers the compiler read for it are unchanged.
        character(len=512), intent(in) :: sources(:)
        integer, intent(in) :: n_sources
        character(len=*), intent(in) :: package_dir, project_dir, obj_dir, log_file
        character(len=512), allocatable, intent(inout) :: objects(:)
        integer, intent(inout) :: n_objects
        integer, intent(out) :: exitcode
        logical, intent(in) :: include_dev_deps
        type(fpm_config_t), allocatable :: config
        type(source_interfaces_t) :: no_modules
        type(node_text_t) :: commands(n_sources)
        character(len=512) :: outputs(n_sources), logs(n_sources)
        character(len=HASH_LEN) :: command_keys(n_sources), key, headers, no_interface
        character(len=512), allocatable :: directories(:), dep_objects(:)
        integer :: n_args(n_sources), exits(n_sources)
        integer :: n_directories, n_dep_objects, i, j, team_size
        character(len=8) :: tool

        exitcode = 0
        if (n_sources == 0) return
        call fpm_config_allocate(config)
        call fpm_config_parse(package_dir, config, exitcode)
        if (exitcode /= 0) return
        ! Dependency libraries consume their regular closure. Only sources
        ! owned by the root may receive that root's development headers.
        call find_dep_artifacts(package_dir, config, directories, n_directories, &
            dep_objects, n_dep_objects, include_dev_deps)
        allocate (no_modules%modules(0), no_modules%submodules(0))
        do i = 1, n_sources
            call make_obj_path(trim(sources(i)), project_dir, obj_dir, outputs(i))
            n_args(i) = 0
            tool = 'gcc'
            if (is_cxx_source(sources(i))) tool = 'g++'
            call argv_push(commands(i)%s, n_args(i), trim(tool))
            if (tool == 'g++') then
                call argv_push(commands(i)%s, n_args(i), '-std=c++17')
                call argv_push(commands(i)%s, n_args(i), '-fPIC')
            end if
            call argv_push(commands(i)%s, n_args(i), '-c')
            do j = 1, n_directories
                call argv_push(commands(i)%s, n_args(i), '-I')
                call argv_push(commands(i)%s, n_args(i), trim(directories(j)))
            end do
            call argv_push(commands(i)%s, n_args(i), '-MD')
            call argv_push(commands(i)%s, n_args(i), '-MF')
            call argv_push(commands(i)%s, n_args(i), trim(outputs(i))//'.d')
            call argv_push(commands(i)%s, n_args(i), '-o')
            call argv_push(commands(i)%s, n_args(i), trim(outputs(i)))
            call argv_push(commands(i)%s, n_args(i), trim(sources(i)))
            call text_digest(memo_tool_key(trim(tool))//compiler_environment_key()// &
                commands(i)%s, command_keys(i))
            call make_tmpfile('fo_c_compile', logs(i))
        end do
        exits = 0
        team_size = max(1, min(n_sources, native_jobs()))
        !$omp parallel do if(n_sources > 1) num_threads(team_size) schedule(dynamic) &
        !$omp& private(key, headers, no_interface)
        do i = 1, n_sources
            call depfile_digest(trim(outputs(i))//'.d', headers)
            key = cache_digest([command_keys(i), headers], 2)
            if (ledger_hit(outputs(i), key, no_modules, '', no_interface)) cycle
            call process_run_argv_logged('', commands(i)%s, n_args(i), trim(logs(i)), &
                .true., build_timeout_seconds(), exits(i))
            if (exits(i) /= 0) cycle
            ! The list of headers is new now. Without one nothing is recorded.
            call depfile_digest(trim(outputs(i))//'.d', headers)
            if (headers == 'no-depfile') cycle
            key = cache_digest([command_keys(i), headers], 2)
            call ledger_write(outputs(i), key, no_modules, '', '')
        end do
        !$omp end parallel do
        do i = 1, n_sources
            call append_log_file(trim(logs(i)), log_file)
            if (exits(i) /= 0 .and. exitcode == 0) exitcode = exits(i)
        end do
        if (exitcode /= 0) return
        call reserve(objects, n_objects + n_sources)
        objects(n_objects + 1:n_objects + n_sources) = outputs
        n_objects = n_objects + n_sources
    end subroutine compile_c_family

    subroutine link_binary(project_dir, prog_obj, lib_objs, n_lib_objs, dep_objs, n_dep_objs, &
            link_libs, n_link_libs, output, log_file, exitcode, flags, &
            cache, base_digest, exact_flags, compiler_identity, fixed_digest, members)
        character(len=*), intent(in) :: project_dir
        character(len=*), intent(in) :: prog_obj, output, log_file
        character(len=512), intent(in) :: lib_objs(:)
        integer, intent(in) :: n_lib_objs
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link_libs
        integer, intent(out) :: exitcode
        ! user flags forwarded to linker (e.g. -fsanitize=address needs to be
        ! present at link time so the runtime library is linked in)
        character(len=*), intent(in), optional :: flags
        ! Link-cache handle and the precomputed digest of all shared link
        ! inputs (library + dep objects + resolved archives). When both are
        ! present, the link is an action keyed by (toolchain, flags, base_digest,
        ! this program object): a cache hit restores the binary instead of
        ! relinking. Linking is the dominant warm-build cost otherwise.
        type(cache_t), intent(in), optional :: cache
        character(len=*), intent(in), optional :: base_digest
        logical, intent(in), optional :: exact_flags
        character(len=*), intent(in), optional :: compiler_identity
        !! The archive that is the first of lib_objs holds members, and
        !! fixed_digest stands for all other shared inputs. An executable stays
        !! while the members it was linked from are unchanged.
        character(len=*), intent(in), optional :: fixed_digest
        character(len=512), intent(in), optional :: members(:)

        character(len=:), allocatable :: packed
        character(len=8) :: debug_links
        integer :: debug_status
        integer :: n_args
        logical :: do_cache, restored, use_lld, by_members, needs_execstack, traced
        character(len=HASH_LEN) :: action_id, prog_key, members_key
        character(len=HASH_LEN) :: step_key, member_digest
        character(len=512) :: key_parts(8), step_parts(3), lld_log, compiler
        character(len=1024) :: step_file
        character(len=:), allocatable :: known_names, member_state
        character(len=:), allocatable :: link_flags
        character(len=1024) :: stage_dir, staged_output, restore_bin
        character(len=:), allocatable :: flags_str, command, lib_flags, display
        integer :: store_ierr, reserve_rc, copy_rc, rename_rc
        logical :: valid_image

        flags_str = ''
        if (present(flags)) flags_str = trim(flags)
        exitcode = 1
        call fc_command_into(command)
        call select_linker(command, use_lld)
        if (present(exact_flags)) then
            if (exact_flags) use_lld = .false.
        end if

        by_members = .false.
        member_digest = ''
        do_cache = present(cache) .and. present(base_digest)
        if (do_cache) do_cache = len_trim(base_digest) > 0
        if (do_cache) then
            call cache_file_digest(prog_obj, prog_key)
            key_parts(1) = 'fo-link-4'
            if (present(exact_flags)) then
                if (exact_flags) key_parts(1) = 'fo-declared-link-2'
            end if
            key_parts(2) = trim(command)
            key_parts(3) = 'default'
            if (use_lld) key_parts(3) = 'lld-with-default-fallback'
            key_parts(4) = flags_str
            call link_lib_flags_into(project_dir, link_libs, n_link_libs, lib_flags)
            key_parts(5) = trim(lib_flags)
            key_parts(6) = trim(base_digest)
            key_parts(7) = trim(prog_key)
            ! The parallel test loop resolved this before starting workers.
            ! Redetection clears the shared executable path while a peer may
            ! be packing argv, making its object file become argv[0].
            if (present(compiler_identity)) then
                compiler = compiler_identity
            else
                call detect_compiler(compiler)
            end if
            key_parts(8) = compiler
            action_id = cache_digest(key_parts, 8)
            by_members = present(fixed_digest) .and. present(members) .and. &
                n_lib_objs > 0
            if (by_members) by_members = len_trim(fixed_digest) > 0
            if (by_members) then
                key_parts(6) = 'members '//trim(fixed_digest)
                members_key = cache_digest(key_parts, 8)
                if (link_members_current(project_dir, output, members_key)) then
                    exitcode = 0
                    return
                end if
                call find_members()
            end if
            ! Fast path: the output is already the binary this action produces.
            ! Leave it untouched - no relink, no copy. This is what keeps warm
            ! builds cheap when outputs are large (2.4 GB of static binaries).
            call cache_binary_matches(cache, action_id, output, restored)
            if (restored) then
                call native_image_valid(output, valid_image)
                if (valid_image) then
                    if (by_members) call record_members()
                    exitcode = 0
                    return
                end if
            end if
        end if

        call reserve_link_stage(output, stage_dir, staged_output, reserve_rc)
        if (reserve_rc /= 0) then
            call append_artifact_error(log_file, &
                'fo: could not reserve executable staging directory')
            exitcode = 1
            return
        end if
        if (do_cache) then
            ! Restore into the owned stage, then publish it with the same atomic
            ! rename used for a fresh linker output.
            restore_bin = trim(stage_dir)//'/cached'
            call cache_restore_binary(cache, action_id, restore_bin, restored)
            if (restored) then
                copy_rc = fs_copy_exec(trim(restore_bin), trim(staged_output))
                call fs_remove_file(trim(restore_bin))
                if (copy_rc == 0) then
                    call native_image_valid(staged_output, valid_image)
                    if (valid_image) then
                        rename_rc = fs_rename(trim(staged_output), trim(output))
                        if (rename_rc == 0) then
                            if (by_members) call record_members()
                            call fs_remove_tree(trim(stage_dir))
                            exitcode = 0
                            return
                        end if
                    end if
                end if
            end if
            call fs_remove_tree(trim(stage_dir))
            call reserve_link_stage(output, stage_dir, staged_output, reserve_rc)
            if (reserve_rc /= 0) then
                call append_artifact_error(log_file, &
                    'fo: could not reserve executable staging directory')
                exitcode = 1
                return
            end if
        end if

        ! Build an argv vector (no /bin/sh): quote-proof and async-signal-safe,
        ! since link_binary runs inside the parallel test loop where a shell
        ! fork would corrupt libgomp.
        call get_environment_variable('FO_DEBUG_LINKS', debug_links, &
            status=debug_status)
        call make_link_argv(project_dir, prog_obj, lib_objs, n_lib_objs, dep_objs, &
            n_dep_objs, link_libs, n_link_libs, staged_output, flags_str, use_lld, &
            packed, n_args, exact_flags=exact_flags)
        if (debug_status == 0 .and. len_trim(debug_links) > 0) then
            call argv_display_into(packed, display)
            write (error_unit, '(a)') 'fo link: '//display
        end if
        traced = use_lld .or. (by_members .and. is_macos())
        if (traced) then
            link_flags = flags_str
            if (by_members) then
                ! With -t Apple's linker names every member, taken or not.
                if (is_macos()) then
                    link_flags = link_flags//' -Wl,-v,-why_load'
                else
                    link_flags = link_flags//' -Wl,-t'
                end if
            end if
            call make_tmpfile('fo_lld_link', lld_log)
            call make_link_argv(project_dir, prog_obj, lib_objs, n_lib_objs, dep_objs, &
                n_dep_objs, link_libs, n_link_libs, staged_output, link_flags, use_lld, &
                packed, n_args, exact_flags=exact_flags)
            call process_run_argv_logged('', packed, n_args, lld_log, .true., &
                build_timeout_seconds(), exitcode)
            if (exitcode /= 0 .and. use_lld) then
                ! GNU ld grants what the objects ask for, lld wants to be told.
                call file_mentions(lld_log, 'requires an executable stack', &
                    needs_execstack)
                if (needs_execstack) then
                    call truncate_file(lld_log)
                    call make_link_argv(project_dir, prog_obj, lib_objs, n_lib_objs, &
                        dep_objs, n_dep_objs, link_libs, n_link_libs, staged_output, &
                        link_flags//' -Wl,-z,execstack', use_lld, packed, n_args, &
                        exact_flags=exact_flags)
                    call process_run_argv_logged('', packed, n_args, lld_log, .true., &
                        build_timeout_seconds(), exitcode)
                end if
            end if
        end if
        if (.not. traced .or. exitcode /= 0) then
            if (traced) call delete_tmpfile(lld_log)
            traced = .false.
            member_digest = ''
            call fs_remove_file(trim(staged_output))
            call make_link_argv(project_dir, prog_obj, lib_objs, n_lib_objs, dep_objs, &
                n_dep_objs, link_libs, n_link_libs, staged_output, flags_str, .false., &
                packed, n_args, exact_flags=exact_flags)
            if (use_lld .and. debug_status == 0 .and. len_trim(debug_links) > 0) then
                call argv_display_into(packed, display)
                write (error_unit, '(a)') 'fo link fallback: '//display
            end if
            call process_run_argv_logged('', packed, n_args, log_file, .true., &
                build_timeout_seconds(), exitcode)
        end if
        if (exitcode == 124) call append_build_hang_hint(log_file, &
            'link of '//trim(output), build_timeout_seconds())

        if (exitcode /= 0) then
            call fs_remove_tree(trim(stage_dir))
            return
        end if
        call native_image_valid(staged_output, valid_image)
        if (.not. valid_image) then
            call append_artifact_error(log_file, &
                'fo: linker output is not a valid executable image')
            if (traced) call delete_tmpfile(lld_log)
            call fs_remove_tree(trim(stage_dir))
            exitcode = 1
            return
        end if
        if (traced) then
            if (by_members) call keep_members()
            call delete_tmpfile(lld_log)
        end if
        ! Cache only this producer's private bytes. Once published, output may
        ! immediately be replaced by a different action's complete binary.
        if (do_cache) &
            call cache_store_binary(cache, action_id, staged_output, store_ierr)
        rename_rc = fs_rename(trim(staged_output), trim(output))
        if (rename_rc /= 0) then
            call append_artifact_error(log_file, &
                'fo: could not atomically publish executable')
            exitcode = 1
        else if (by_members) then
            call record_members()
        end if
        call fs_remove_tree(trim(stage_dir))

    contains

        subroutine find_members()
            !! The cached executable for the present members, whatever else is
            !! in the library. A key leads to the names of the members of the
            !! link first seen with it, the names and their present content to
            !! the next key. Names that come twice are complete: the key covers
            !! the content of all of them, and action_id becomes that of the
            !! executable. step_key is where the way ends.
            character(len=:), allocatable :: names
            integer :: status
            logical :: found

            step_key = members_key
            known_names = ''
            member_state = ''
            do
                call make_tmpfile('fo_link_members', step_file)
                call cache_restore_binary(cache, step_action('names'), step_file, found)
                status = 1
                if (found) call read_text_file_alloc(trim(step_file), names, status)
                call delete_tmpfile(step_file)
                if (status /= 0) exit
                if (names == known_names) then
                    action_id = step_action('executable')
                    return
                end if
                call next_step(names, found)
                if (.not. found) exit
            end do
            member_digest = ''
        end subroutine find_members

        subroutine keep_members()
            !! Continues the way of find_members with the members of this link.
            character(len=:), allocatable :: names
            logical :: found

            call link_members_names(lld_log, lib_objs(1), names)
            member_digest = ''
            if (len(names) == 0) return
            if (names /= known_names) then
                call store_names(names)
                call next_step(names, found)
                if (.not. found) return
            else
                call link_members_state(names, members, member_state, member_digest)
            end if
            call store_names(names)
            action_id = step_action('executable')
        end subroutine keep_members

        subroutine next_step(names, found)
            character(len=*), intent(in) :: names
            logical, intent(out) :: found

            call link_members_state(names, members, member_state, member_digest)
            found = len_trim(member_digest) > 0
            if (.not. found) return
            known_names = names
            step_parts(1) = 'fo-link-step-1'
            step_parts(2) = step_key
            step_parts(3) = member_digest
            step_key = cache_digest(step_parts, 3)
        end subroutine next_step

        subroutine store_names(names)
            character(len=*), intent(in) :: names
            integer :: unit, status

            step_file = trim(stage_dir)//'/members'
            open (newunit=unit, file=trim(step_file), status='replace', &
                action='write', access='stream', form='unformatted', iostat=status)
            if (status /= 0) return
            write (unit, iostat=status) names
            close (unit)
            if (status == 0) call cache_store_binary(cache, step_action('names'), &
                step_file, status)
        end subroutine store_names

        character(len=HASH_LEN) function step_action(what)
            character(len=*), intent(in) :: what

            step_parts(1) = 'fo-link-'//what//'-1'
            step_parts(2) = step_key
            step_action = cache_digest(step_parts, 2)
        end function step_action

        subroutine record_members()
            if (len_trim(member_digest) > 0) call link_members_record(project_dir, &
                output, members_key, member_state)
        end subroutine record_members
    end subroutine link_binary

    subroutine file_mentions(path, words, found)
        character(len=*), intent(in) :: path, words
        logical, intent(out) :: found
        character(len=:), allocatable :: text
        integer :: ierr

        call read_text_file_alloc(trim(path), text, ierr)
        found = .false.
        if (ierr == 0) found = index(text, words) > 0
    end subroutine file_mentions

    subroutine link_fixed_digest(project_dir, members, objects, n_objects, dep_objs, n_dep, &
            link_libs, n_link, digest)
        !! Digest of the shared link inputs without the content of the archive
        !! members: which members there are, the objects linked beside the
        !! archive, the dependency objects and the external libraries.
        character(len=*), intent(in) :: project_dir
        character(len=512), intent(in) :: members(:), objects(:), dep_objs(:)
        integer, intent(in) :: n_objects, n_dep, n_link
        character(len=128), intent(in) :: link_libs(*)
        character(len=HASH_LEN), intent(out) :: digest
        character(len=:), allocatable :: text
        integer :: i

        call link_base_digest(project_dir, objects, n_objects, dep_objs, n_dep, &
            link_libs, n_link, digest)
        if (len_trim(digest) == 0) return
        text = digest//new_line('a')
        do i = 1, size(members)
            text = text//trim(members(i)(index(members(i), '/', back=.true.) + 1:))// &
                new_line('a')
        end do
        digest = text_content_key(text)
    end subroutine link_fixed_digest

    subroutine reserve_link_stage(output, stage_dir, staged_output, reserve_rc)
        character(len=*), intent(in) :: output
        character(len=*), intent(out) :: stage_dir, staged_output
        integer, intent(out) :: reserve_rc

        character(len=1024) :: parent_dir
        integer :: i, slash
        logical :: exists

        slash = index(trim(output), '/', back=.true.)
        parent_dir = '.'
        if (slash == 1) then
            parent_dir = '/'
        else if (slash > 1) then
            parent_dir = output(:slash - 1)
        end if
        reserve_rc = 1
        do i = 1, 100
            call make_sibling_tmpfile(trim(parent_dir)//'/.fo-link', stage_dir)
            reserve_rc = fs_mkdir_excl(trim(stage_dir))
            if (reserve_rc /= 0) then
                if (reserve_rc < 0) return
                cycle
            end if
            staged_output = trim(stage_dir)//'/binary'
            if (fs_is_windows()) staged_output = trim(staged_output)//'.exe'
            inquire (file=trim(staged_output), exist=exists)
            if (.not. exists) return
            call fs_remove_tree(trim(stage_dir))
            reserve_rc = 1
        end do
    end subroutine reserve_link_stage

    subroutine make_link_argv(project_dir, prog_obj, lib_objs, n_lib_objs, dep_objs, &
            n_dep_objs, link_libs, n_link_libs, output, flags, use_lld, packed, n_args, &
            install_name, exact_flags)
        character(len=*), intent(in) :: project_dir, prog_obj, output, flags
        character(len=512), intent(in) :: lib_objs(:)
        integer, intent(in) :: n_lib_objs
        character(len=512), intent(in) :: dep_objs(:)
        integer, intent(in) :: n_dep_objs
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link_libs
        logical, intent(in) :: use_lld
        character(len=:), allocatable, intent(out) :: packed
        integer, intent(out) :: n_args
        character(len=*), intent(in), optional :: install_name
        logical, intent(in), optional :: exact_flags

        integer :: i
        character(len=512) :: policy_flag
        character(len=:), allocatable :: lib_flags, link_policy
        logical :: declared_link

        n_args = 0
        call append_fc_command(packed, n_args)
        if (use_lld) call argv_push(packed, n_args, '-fuse-ld=lld')
        call argv_push(packed, n_args, prog_obj)
        ! Ordinary dependency objects may call into the project archive.
        ! Introduce those references before the linker scans its members.
        do i = 1, n_dep_objs
            call argv_push(packed, n_args, dep_objs(i))
        end do
        do i = 1, n_lib_objs
            call argv_push(packed, n_args, lib_objs(i))
        end do
        declared_link = .false.
        if (present(exact_flags)) declared_link = exact_flags
        if (declared_link) then
            do i = 1, n_link_libs
                if (index(trim(link_libs(i)), '/') > 0 .or. &
                    index(trim(link_libs(i)), achar(92)) > 0 .or. &
                    index(trim(link_libs(i)), '-') == 1) then
                    call argv_push(packed, n_args, trim(link_libs(i)))
                else
                    call argv_push(packed, n_args, '-l'//trim(link_libs(i)))
                end if
            end do
        else
            call link_lib_flags_into(project_dir, link_libs, n_link_libs, lib_flags)
            call argv_push_split_nl(packed, n_args, lib_flags)
        end if
        ! flang's driver does not add Homebrew's libomp to the link search, so
        ! -fopenmp links fail with "library 'omp' not found". Add it (harmless
        ! when the build does not use OpenMP) plus an rpath for runtime.
        if (fc_is_flang() .and. is_macos()) then
            call argv_push(packed, n_args, '-L/opt/homebrew/opt/libomp/lib')
            call argv_push(packed, n_args, '-Wl,-rpath,/opt/homebrew/opt/libomp/lib')
        end if
        if (len_trim(flags) > 0) call argv_push_split(packed, n_args, flags)
        policy_flag = ''
        if (present(exact_flags)) then
            if (.not. exact_flags) then
                call fc_link_policy_flags_into(link_policy)
                policy_flag = link_policy
            end if
        else
            call fc_link_policy_flags_into(link_policy)
            policy_flag = link_policy
        end if
        if (len_trim(policy_flag) > 0) call argv_push_split(packed, n_args, policy_flag)
        if (present(install_name)) then
            if (len_trim(install_name) > 0) &
                call argv_push(packed, n_args, &
                '-Wl,-install_name,'//trim(install_name))
        end if
        call argv_push(packed, n_args, '-o')
        call argv_push(packed, n_args, output)
    end subroutine make_link_argv

    function argv_display(packed) result(text)
        !! Render a packed NUL-separated argv buffer as a space-joined string
        !! for human-readable debug output only.
        character(len=*), intent(in) :: packed
        character(len=:), allocatable :: text

        call argv_display_into(packed, text)
    end function argv_display

    subroutine argv_display_into(packed, text)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=*), intent(in) :: packed
        character(len=:), allocatable, intent(out) :: text
        integer :: i

        text = packed
        do i = 1, len(text)
            if (text(i:i) == char(0)) text(i:i) = ' '
        end do
        text = trim(text)
    end subroutine argv_display_into

    function link_lib_flags(project_dir, link_libs, n_link_libs) result(flags)
        !! Resolve each `link` lib to a concrete archive on a search path and
        !! link it by absolute path, preferring a static .a so the binary does
        !! not depend on LIBRARY_PATH at link or run time. Libs found only via
        !! the system default search (libm, libstdc++, ...) keep -lname. Returns
        !! the space-prefixed flag string so the caller mutates its own cmd
        !! buffer (passing the deferred-length cmd through an assumed-length
        !! intent(inout) dummy dropped the appended tokens via copy-out).
        character(len=*), intent(in) :: project_dir
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link_libs
        character(len=:), allocatable :: flags

        call link_lib_flags_into(project_dir, link_libs, n_link_libs, flags)
    end function link_lib_flags

    subroutine link_lib_flags_into(project_dir, link_libs, n_link_libs, flags)
        ! Threads call this form: gfortran keeps a deferred-length function
        ! result's length in a static caller temporary (GCC PR 113797).
        character(len=*), intent(in) :: project_dir
        character(len=128), intent(in) :: link_libs(*)
        integer, intent(in) :: n_link_libs
        character(len=:), allocatable, intent(out) :: flags

        character(len=512), allocatable :: dirs(:)
        character(len=1024) :: token
        integer :: n_dirs, n_env, i

        flags = ''
        call build_lib_search_dirs(dirs, n_dirs, n_env)
        do i = 1, n_link_libs
            call resolve_link_token(project_dir, trim(link_libs(i)), dirs, n_dirs, n_env, &
                token)
            ! Newline-join so the caller can split with argv_push_split_nl,
            ! which preserves spaces in resolved library paths. Tokens are
            ! passed straight to the linker via argv (shell-free build), so
            ! they must NOT be shell-quoted.
            flags = flags//new_line('a')//trim(token)
        end do
    end subroutine link_lib_flags_into

    subroutine file_basename(path, name)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: name

        character(len=512) :: base
        integer :: slash, dot, n

        n = len_trim(path)
        slash = index(path(1:n), '/', back=.true.)
        if (slash > 0) then
            base = path(slash + 1:n)
        else
            base = trim(path)
        end if
        dot = index(trim(base), '.', back=.true.)
        if (dot > 1) then
            name = base(1:dot - 1)
        else
            name = trim(base)
        end if
    end subroutine file_basename

    subroutine truncate_file(path)
        character(len=*), intent(in) :: path
        integer :: u, ios
        open (newunit=u, file=trim(path), status='replace', iostat=ios)
        if (ios == 0) close (u)
    end subroutine truncate_file

    subroutine package_source_flags(sources, flags, root_config, deps, n_deps, out, ierr)
        !! Manifest compile choices belong to the package defining a source.
        !! Profile/user flags stay shared; root manifest choices must not leak.
        character(len=*), intent(in) :: sources(:), flags
        type(fpm_config_t), intent(in) :: root_config
        type(resolved_src_t), intent(in) :: deps(:)
        integer, intent(in) :: n_deps
        character(len=*), intent(out) :: out(:)
        integer, intent(out) :: ierr
        type(fpm_config_t), allocatable :: dep_config
        type(compiler_dialect_t) :: dialect
        character(len=:), allocatable :: shared, package_flags, prefix, flag_text
        integer :: i, d, k, parse_ierr, n
        integer, allocatable :: owner_lengths(:)

        ierr = 0
        if (len_trim(flags) > len(out)) then
            call flags_too_long('(shared flags)', len(out), ierr)
            return
        end if
        allocate (owner_lengths(size(sources)))
        owner_lengths = 0
        out = flags
        shared = flags
        dialect = compiler_dialect(fc_command())
        package_flags = manifest_compile_flags(root_config, dialect)
        do while (len_trim(package_flags) > 0)
            k = index(package_flags, ' ')
            if (k == 0) k = len_trim(package_flags) + 1
            call remove_manifest_flag(shared, package_flags(:k - 1))
            package_flags = adjustl(package_flags(k:))
        end do
        call fpm_config_allocate(dep_config)
        do d = 1, n_deps
            call fpm_config_parse(trim(deps(d)%dir), dep_config, parse_ierr)
            if (parse_ierr /= 0) cycle
            package_flags = manifest_compile_flags(dep_config, dialect)
            prefix = trim(deps(d)%src_dir)//'/'
            n = len(prefix)
            do i = 1, size(sources)
                if (len_trim(sources(i)) < n) cycle
                if (sources(i)(:n) /= prefix) cycle
                if (n <= owner_lengths(i)) cycle
                owner_lengths(i) = n
                flag_text = trim(adjustl(package_flags))//' '//trim(shared)
                if (len_trim(flag_text) > len(out(i))) then
                    call flags_too_long(sources(i), len(out(i)), ierr)
                    return
                end if
                out(i) = flag_text
            end do
        end do
    end subroutine package_source_flags

    subroutine flags_too_long(source, limit, ierr)
        character(len=*), intent(in) :: source
        integer, intent(in) :: limit
        integer, intent(out) :: ierr

        write (error_unit, '(a,i0,a)') 'fo: compile flags for '//trim(source)// &
            ' exceed ', limit, ' characters'
        ierr = 1
    end subroutine flags_too_long

    function manifest_compile_flags(config, dialect) result(flags)
        type(fpm_config_t), intent(in) :: config
        type(compiler_dialect_t), intent(in) :: dialect
        character(len=:), allocatable :: flags, mapped
        integer :: i

        flags = ''
        if (config%implicit_typing) then
            mapped = dialect%translate_flag('-fno-implicit-none')
        else
            mapped = dialect%translate_flag('-fimplicit-none')
        end if
        if (len_trim(mapped) > 0) flags = mapped
        if (.not. config%implicit_external) then
            mapped = dialect%translate_flag('-Werror=implicit-interface')
            if (len_trim(mapped) > 0) flags = trim(flags)//' '//mapped
        end if
        if (config%source_form /= 'default') then
            mapped = dialect%translate_flag('-f'//trim(config%source_form)//'-form')
            if (len_trim(mapped) > 0) flags = trim(flags)//' '//mapped
        end if
        do i = 1, config%n_flags
            mapped = dialect%translate_flag(config%flags(i))
            if (len_trim(mapped) > 0) flags = trim(flags)//' '//mapped
        end do
        ! Package defaults precede request flags, so --debug and --asan retain
        ! their explicit debug information even when the manifest defaults to g0.
        mapped = dialect%debug_info_flag(config%debug_info)
        if (len_trim(mapped) > 0) flags = trim(flags)//' '//mapped
        flags = trim(adjustl(flags))
    end function manifest_compile_flags

    subroutine remove_manifest_flag(flags, flag)
        !! Remove one manifest occurrence, retaining a repeated user override.
        character(len=:), allocatable, intent(inout) :: flags
        character(len=*), intent(in) :: flag
        character(len=:), allocatable :: padded, needle
        integer :: pos
        if (len_trim(flag) == 0) return
        padded = ' '//trim(flags)//' '
        needle = ' '//trim(flag)//' '
        pos = index(padded, needle)
        if (pos == 0) return
        flags = trim(adjustl(padded(:pos)//padded(pos + len(needle):)))
    end subroutine remove_manifest_flag

    subroutine merge_flags(config, flag_text)
        type(fpm_config_t), intent(in) :: config
        character(len=*), intent(inout) :: flag_text
        character(len=1024) :: combined
        character(len=:), allocatable :: mapped
        type(compiler_dialect_t) :: dialect

        combined = ''
        dialect = compiler_dialect(fc_command())
        ! fpm openmp metapackage -> the selected compiler's OpenMP flag.
        if (config%openmp) combined = trim(dialect%openmp_flag())
        combined = trim(combined)//' '//manifest_compile_flags(config, dialect)
        if (len_trim(flag_text) > 0) then
            if (len_trim(combined) > 0) then
                combined = trim(combined)//' '//trim(flag_text)
            else
                combined = trim(flag_text)
            end if
        end if
        ! Required PIC must survive both manifest and request flags for shared
        ! libraries to link without relocation errors.
        mapped = dialect%pic_flag(config%pic)
        if (len_trim(mapped) > 0) then
            if (len_trim(combined) > 0) then
                combined = trim(combined)//' '//trim(mapped)
            else
                combined = trim(mapped)
            end if
        end if
        flag_text = combined
    end subroutine merge_flags

    subroutine dependents_index(dag, selected, n_unmet, rdep_ptr, rdep_idx)
        !! For each selected unit: how many selected units it uses (n_unmet),
        !! and which selected units use it (rdep_idx(rdep_ptr(n):rdep_ptr(n+1)-1)).
        type(dag_t), intent(in) :: dag
        logical, intent(in) :: selected(:)
        integer, intent(out) :: n_unmet(:), rdep_ptr(:)
        integer, allocatable, intent(out) :: rdep_idx(:)
        integer, allocatable :: fill(:)
        integer :: n, j, d

        n_unmet = 0
        rdep_ptr = 0
        do n = 1, dag%n_nodes
            if (.not. selected(n)) cycle
            do j = 1, dag%nodes(n)%n_edges
                d = dag%nodes(n)%edges(j)
                if (d < 1 .or. d > dag%n_nodes) cycle
                if (.not. selected(d)) cycle
                n_unmet(n) = n_unmet(n) + 1
                rdep_ptr(d + 1) = rdep_ptr(d + 1) + 1
            end do
        end do
        rdep_ptr(1) = 1
        do n = 1, dag%n_nodes
            rdep_ptr(n + 1) = rdep_ptr(n) + rdep_ptr(n + 1)
        end do
        allocate (rdep_idx(max(1, rdep_ptr(dag%n_nodes + 1) - 1)), fill(dag%n_nodes))
        fill = rdep_ptr(1:dag%n_nodes)
        do n = 1, dag%n_nodes
            if (.not. selected(n)) cycle
            do j = 1, dag%nodes(n)%n_edges
                d = dag%nodes(n)%edges(j)
                if (d < 1 .or. d > dag%n_nodes) cycle
                if (.not. selected(d)) cycle
                rdep_idx(fill(d)) = n
                fill(d) = fill(d) + 1
            end do
        end do
    end subroutine dependents_index

end module fo_gfortran_build
