module fo_gremlin_context
    use, intrinsic :: iso_fortran_env, only: int64, dp => real64
    use, intrinsic :: iso_c_binding, only: c_long_long
    use fo_cache, only: HASH_LEN, cache_digest
    use fo_build_backend, only: backend_t, detect_backend, BACKEND_CMAKE, BACKEND_NONE
    use fo_cmake_generation, only: cmake_capture_inventory, cmake_capture_cleanup, &
        cmake_capture_private_build
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse, fpm_dep_t, &
        dep_kind, DEP_PATH
    use fo_dep_update, only: dep_acquire_sources
    use fo_dep_resolve, only: resolved_src_t, MAX_RESOLVED, &
        resolve_dep_srcs, resolve_dev_dep_srcs
    use fo_gremlin_generation, only: generation_context_t, &
        generation_t, generation_capture, generation_load_inventory, &
        generation_toolchain_key, generation_model_key
    use fo_driver, only: driver_pin_t
    use fo_input_inventory, only: input_declaration_t, input_inventory_t, &
        input_inventory_discover, input_inventory_declarations_from_config
    use fo_gremlin_state, only: gremlin_generation_register_lease_at, gremlin_lease_t
    use fo_change_watch, only: change_watch_t, change_watch_add_context, change_watch_add_root
    use fo_process, only: argv_push, process_cancel_pid, process_poll_pid, &
        process_start_argv_logged, process_self_executable
    use fortstd_hash, only: sha256_file
    use fo_compiler_memo, only: compiler_memo_load
    use fo_util, only: make_tmpfile, make_sibling_tmpfile, delete_tmpfile, read_text_file
    use fo_fs, only: fs_find_executable, fs_sleep_ms, fs_tree_fingerprint, fs_rename, &
        fs_path_is_absolute
    implicit none
    private

    integer, parameter :: PATH_LEN = 4096

    public :: capture_candidate, generation_inventory_restore, case_identity_capture
    public :: common_generation_cas_root

contains

    function missing_path_dependency(project_dir) result(message)
        !! Name the first declared path dependency whose tree is absent.
        character(len=*), intent(in) :: project_dir
        character(len=:), allocatable :: message
        type(fpm_config_t) :: config
        type(fpm_dep_t) :: dep
        character(len=PATH_LEN) :: root
        integer :: i, status
        logical :: exists

        message = ''
        call fpm_config_parse(project_dir, config, status)
        if (status /= 0) return
        do i = 1, config%n_deps + config%n_dev_deps
            if (i <= config%n_deps) then
                dep = config%deps(i)
            else
                dep = config%dev_deps(i - config%n_deps)
            end if
            if (dep_kind(dep) /= DEP_PATH) cycle
            root = trim(dep%path)
            if (.not. fs_path_is_absolute(root)) &
                root = trim(project_dir)//'/'//trim(root)
            inquire (file=trim(root)//'/fpm.toml', exist=exists)
            if (exists) cycle
            message = 'cannot capture input tree dependency:'//trim(dep%name)
            return
        end do
    end function missing_path_dependency

    subroutine capture_candidate(project_dir, driver_pin, generation, lease, ok, &
            registration_error, message, change_watch, previous_inventory, build_root)
        character(len=*), intent(in) :: project_dir
        type(driver_pin_t), intent(in) :: driver_pin
        type(generation_t), intent(out) :: generation
        type(gremlin_lease_t), intent(out) :: lease
        logical, intent(out) :: ok
        integer, intent(out) :: registration_error
        character(len=*), intent(out) :: message
        type(change_watch_t), intent(inout), optional :: change_watch
        type(input_inventory_t), intent(in), optional :: previous_inventory
        !! The lane's private CMake build tree, seeded from any explicit caller tree.
        character(len=*), intent(in), optional :: build_root

        type(backend_t) :: backend
        type(generation_context_t) :: context
        type(input_inventory_t) :: input_inventory
        type(input_declaration_t), allocatable :: declarations(:)
        character(len=PATH_LEN) :: cas_root
        character(len=PATH_LEN) :: watch_message
        integer :: ierr, cleanup_status

        registration_error = 0
        backend = detect_backend(project_dir)
        if (backend%kind == BACKEND_NONE) then
            message = 'no supported project manifest; expected fpm.toml or CMakeLists.txt'
            ok = .false.
            return
        end if
        ierr = 0
        if (backend%kind /= BACKEND_CMAKE) &
            call dep_acquire_sources(project_dir, ierr)
        if (ierr /= 0) then
            ! A missing or unreachable dependency is a capture failure the owner
            ! reports and retries on the next change, not an owner fault.
            message = missing_path_dependency(project_dir)
            if (len_trim(message) == 0) &
                message = 'cannot resolve declared dependencies before capture'
            ok = .false.
            return
        end if
        call capture_context(project_dir, context, ierr, message)
        if (ierr /= 0) then
            ok = .false.
            return
        end if
        if (backend%kind == BACKEND_CMAKE) then
            if (present(build_root)) then
                if (len_trim(backend%cmake%configure_preset) == 0) then
                    if (backend%cmake%build_root_hint) then
                        call cmake_capture_private_build(backend, build_root, ierr, message)
                        if (ierr /= 0) then
                            ok = .false.
                            return
                        end if
                    else
                        backend%cmake%build_root = build_root
                    end if
                end if
            end if
            call capture_cmake_inventory(backend, input_inventory, ierr, message, &
                previous_inventory)
            ! A failed configure is a project input failure, reported like a
            ! failed build and retried on the next change.
            if (ierr /= 0) then
                ok = .false.
                return
            end if
        else
            call input_inventory_declarations_from_config(project_dir, declarations, &
                ierr, message)
            if (ierr /= 0) then
                registration_error = ierr
                ok = .false.
                return
            end if
            call input_inventory_discover(project_dir, declarations, input_inventory, &
                ierr, message)
            if (ierr /= 0 .or. .not. input_inventory%valid) then
                registration_error = max(1, ierr)
                ok = .false.
                return
            end if
        end if
        if (ierr /= 0) then
            registration_error = ierr
            ok = .false.
            return
        end if
        context%input_inventory = input_inventory
        context%driver_path = driver_pin%path
        context%driver_digest = driver_pin%digest
        context%driver_size = driver_pin%size
        if (present(change_watch)) then
            call change_watch_add_context(change_watch, context, ierr, watch_message)
            if (ierr /= 0) then
                message = 'cannot watch Gremlin path dependencies: '// &
                    trim(watch_message)
                registration_error = ierr
                ok = .false.
                return
            end if
        end if
        if (present(change_watch) .and. backend%kind /= BACKEND_CMAKE) then
            call watch_registry_versions(change_watch, project_dir, ierr, watch_message)
            if (ierr /= 0) then
                ok = .false.
                registration_error = ierr
                message = trim(watch_message)
                return
            end if
        end if
        call common_generation_cas_root(cas_root, ierr, message)
        if (ierr /= 0) then
            ok = .false.
            return
        end if
        call generation_capture(project_dir, trim(cas_root), context, generation, &
            ierr, message)
        ok = ierr == 0
        if (backend%kind == BACKEND_CMAKE) then
            call cmake_capture_cleanup(context%input_inventory, cleanup_status)
            if (cleanup_status /= 0) then
                ok = .false.
                message = 'cannot clean owned CMake capture metadata'
            end if
        end if
        if (.not. ok) return
        call generation_inventory_restore(generation, ierr, watch_message)
        ! Inventory failure does not invalidate immutable source/build evidence.
        ! Consumers must inspect input_inventory_complete and its diagnostic.
        call gremlin_generation_register_lease_at(generation%root, lease, ierr, message)
        ok = ierr == 0
        if (ierr /= 0) registration_error = ierr
        if (.not. ok) return
        if (.not. present(change_watch)) return
        change_watch%capture_count = change_watch%capture_count + 1
        call observe_test_capture(change_watch%capture_count, generation%identity)
    end subroutine capture_candidate

    subroutine capture_cmake_inventory(backend, inventory, ierr, message, previous)
        type(backend_t), intent(inout) :: backend
        type(input_inventory_t), intent(out) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(input_inventory_t), intent(in), optional :: previous

        ! Native configure may recreate source links without changing their inputs.
        ! Compare the complete current closure before invoking configure again.
        if (present(previous) .and. .not. backend%cmake%capture_preload_changed) then
            if (previous%valid .and. previous%complete) then
                call cmake_capture_inventory(backend, inventory, ierr, message, &
                    configured=.true.)
                if (ierr == 0) then
                    if (inventory%valid .and. inventory%complete) then
                        if (inventory%digest == previous%digest) return
                        if (generation_model_key(inventory, '', .false.) == &
                            generation_model_key(previous, '', .false.)) return
                    end if
                    call cmake_capture_cleanup(inventory, ierr)
                    if (ierr /= 0) then
                        message = 'cannot clean owned CMake comparison metadata'
                        return
                    end if
                end if
            end if
        end if
        call cmake_capture_inventory(backend, inventory, ierr, message)
    end subroutine capture_cmake_inventory

    subroutine case_identity_capture(backend, driver_digest, flags, generation, ok, &
            configured)
        !! The inputs of the case input closure digests of a project as it is
        !! now (generation_case_digests_ensure), without freezing a
        !! generation: its input inventory, toolchain key and the driver
        !! digest. ok = .false. when any is unavailable; no reuse then.
        type(backend_t), intent(inout) :: backend
        !! flags: the configure flags the model was loaded with.
        character(len=*), intent(in) :: driver_digest, flags
        type(generation_t), intent(out) :: generation
        logical, intent(out) :: ok
        !! The backend was configured with these flags by the caller: a CMake
        !! capture reads that configure's reply instead of configuring again.
        logical, intent(in), optional :: configured
        character(len=:), allocatable :: project_dir
        type(generation_context_t) :: context
        type(input_inventory_t) :: inventory
        type(input_declaration_t), allocatable :: declarations(:)
        character(len=PATH_LEN) :: message
        integer :: ierr, cleanup_status

        ok = .false.
        project_dir = trim(backend%project_dir)
        if (backend%kind /= BACKEND_CMAKE) then
            call dep_acquire_sources(project_dir, ierr)
            if (ierr /= 0) return
        end if
        call capture_toolchain(project_dir, context, ierr, message, reuse_probe=.true.)
        if (ierr /= 0) return
        if (backend%kind == BACKEND_CMAKE) then
            call cmake_capture_inventory(backend, inventory, ierr, message, flags, &
                configured)
        else
            call input_inventory_declarations_from_config(project_dir, declarations, &
                ierr, message)
            if (ierr /= 0) return
            call input_inventory_discover(project_dir, declarations, inventory, &
                ierr, message)
        end if
        if (backend%kind == BACKEND_CMAKE) &
            call cmake_capture_cleanup(inventory, cleanup_status)
        if (ierr /= 0 .or. .not. inventory%valid) return
        generation%input_inventory = inventory
        generation%input_inventory_ready = .true.
        generation%input_inventory_complete = inventory%complete
        generation%driver_digest = driver_digest
        generation%toolchain_key = generation_toolchain_key(context%toolchain, &
            context%flags, context%environment)
        ok = .true.
    end subroutine case_identity_capture

    subroutine watch_registry_versions(watch, project_dir, ierr, message)
        type(change_watch_t), intent(inout) :: watch
        character(len=*), intent(in) :: project_dir
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(resolved_src_t), allocatable :: deps(:), devs(:)
        integer :: i, slash, n_deps, n_devs, n_unresolved
        character(len=PATH_LEN) :: root

        ierr = 0
        message = ''
        allocate (deps(MAX_RESOLVED), devs(MAX_RESOLVED))
        call resolve_dep_srcs(project_dir, deps, n_deps, n_unresolved, ierr)
        if (ierr /= 0) return
        call resolve_dev_dep_srcs(project_dir, devs, n_devs, ierr)
        if (ierr /= 0) return
        do i = 1, n_deps + n_devs
            if (i <= n_deps) then
                if (.not. deps(i)%registry_latest) cycle
                root = deps(i)%dir
            else
                if (.not. devs(i - n_deps)%registry_latest) cycle
                root = devs(i - n_deps)%dir
            end if
            slash = index(trim(root), '/', back=.true.)
            if (slash <= 1) cycle
            call change_watch_add_root(watch, root(:slash - 1), ierr, message)
            if (ierr /= 0) return
        end do
    end subroutine watch_registry_versions

    subroutine generation_inventory_restore(generation, ierr, message)
        !! Recovery restores only the canonical inventory captured in the
        !! immutable generation manifest; it never scans a mutable checkout.
        type(generation_t), intent(inout) :: generation
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        ierr = 0
        message = ''
        if (generation%input_inventory_ready) then
            message = trim(generation%input_inventory_diagnostic)
            if (generation%input_inventory%valid) then
                ierr = 0
            else
                ierr = 1
            end if
            return
        end if
        call generation_load_inventory(generation, ierr, message)
        if (.not. generation%input_inventory_ready) then
            generation%input_inventory_ready = .true.
            generation%input_inventory%valid = .false.
            generation%input_inventory_complete = .false.
            generation%input_inventory_diagnostic = trim(message)
            if (len_trim(message) == 0) then
                generation%input_inventory_diagnostic = &
                    'generation manifest did not contain a restorable input inventory'
            end if
            ierr = 1
            return
        end if
        generation%input_inventory_complete = generation%input_inventory%complete
        generation%input_inventory_diagnostic = &
            trim(generation%input_inventory%diagnostic)
        if (ierr /= 0 .or. .not. generation%input_inventory%valid) then
            if (len_trim(generation%input_inventory_diagnostic) == 0) then
                generation%input_inventory_diagnostic = trim(message)
            end if
            ierr = 1
            message = trim(generation%input_inventory_diagnostic)
            return
        end if
        ierr = 0
        message = trim(generation%input_inventory_diagnostic)
    end subroutine generation_inventory_restore

    subroutine observe_test_capture(count, identity)
        !! Explicit test opt-in: replace one bounded record atomically. Observer
        !! failure never changes capture success or the production journal.
        integer, intent(in) :: count
        character(len=*), intent(in) :: identity
        character(len=PATH_LEN) :: path, temporary
        integer :: status, unit, write_status

        call get_environment_variable('FO_GREMLIN_TEST_CAPTURE_COUNTER', path, &
            status=status)
        if (status /= 0 .or. len_trim(path) == 0) return
        call make_sibling_tmpfile(trim(path), temporary)
        open (newunit=unit, file=trim(temporary), status='new', &
            action='write', iostat=status)
        if (status /= 0) return
        write (unit, '(a,i0,a,a,a)', iostat=write_status) '{"count":', count, &
            ',"generation":"', identity, '"}'
        close (unit, iostat=status)
        if (status == 0 .and. write_status == 0) then
            status = fs_rename(trim(temporary), trim(path))
        end if
        call delete_tmpfile(trim(temporary))
    end subroutine observe_test_capture

    subroutine common_generation_cas_root(root, ierr, message)
        !! <Gremlin state base>/fo; the base is fo_gremlin_state_base (C):
        !! FO_GREMLIN_STATE_DIR, else per-user tmpfs, else the cache home.
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_size_t, c_null_char
        character(len=*), intent(out) :: root
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        interface
            integer(c_int) function c_state_base(out, cap) &
                    bind(C, name='fo_gremlin_state_base')
                import :: c_char, c_int, c_size_t
                character(kind=c_char), intent(out) :: out(*)
                integer(c_size_t), value :: cap
            end function c_state_base
        end interface
        character(kind=c_char) :: buffer(PATH_LEN)
        integer :: i, length

        root = ''
        message = ''
        ierr = 1
        if (c_state_base(buffer, int(PATH_LEN, c_size_t)) /= 0_c_int) then
            message = 'no shared Gremlin state base directory is available'
            return
        end if
        length = 0
        do i = 1, PATH_LEN
            if (buffer(i) == c_null_char) exit
            length = i
        end do
        if (length + len('/fo') > len(root)) then
            message = 'shared Gremlin generation CAS path exceeds the supported length'
            return
        end if
        do i = 1, length
            root(i:i) = buffer(i)
        end do
        root = root(1:length)//'/fo'
        ierr = 0
    end subroutine common_generation_cas_root

    subroutine capture_toolchain(project_dir, context, ierr, message, reuse_probe)
        !! Compiler identity, flags and environment of a context: the inputs
        !! of the toolchain key of a generation (generation_toolchain_key).
        character(len=*), intent(in) :: project_dir
        type(generation_context_t), intent(out) :: context
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        !! Take the version line from the build's compiler memo, keyed by the
        !! executable's path, size and time, when it has one. Generations
        !! probe every time.
        logical, intent(in), optional :: reuse_probe

        type(backend_t) :: backend
        type(fpm_config_t), allocatable :: config
        character(len=PATH_LEN) :: compiler_path
        character(len=:), allocatable :: packed
        character(len=PATH_LEN) :: log_file, output_line
        integer :: i, n_args
        integer :: exitcode
        logical :: found, memo_hit

        ierr = 0
        message = ''
        context%toolchain = ''
        context%flags = ''
        context%environment = ''
        backend = detect_backend(project_dir)
        if (backend%kind == BACKEND_CMAKE) then
            call append_environment_value(context%environment, 'FO_BACKEND')
            call append_environment_value(context%environment, 'FO_CMAKE_NATIVE')
            call append_environment_value(context%environment, 'FO_CTEST_DELEGATE')
            call append_environment_value(context%environment, 'FO_CMAKE_BUILD_DIR')
            call append_environment_value(context%environment, 'FO_CMAKE_CONFIG')
            call append_environment_value(context%environment, 'FO_CMAKE_GENERATOR')
            call append_environment_value(context%environment, 'FO_CMAKE_ARGS')
            call append_environment_value(context%environment, 'FO_CMAKE_PROJECT_ARGS')
            call append_environment_value(context%environment, 'FO_CMAKE_CONFIGURE_PRESET')
            call append_environment_value(context%environment, 'FO_CMAKE_BUILD_PRESET')
            call append_environment_value(context%environment, 'FO_CMAKE_BUILD_TARGETS')
            call append_environment_value(context%environment, 'FO_CMAKE_TEST_PRESET')
        else
            allocate (config)
            call fpm_config_parse(project_dir, config, ierr)
            if (ierr /= 0) then
                message = 'cannot parse fpm.toml for generation inputs'
                return
            end if
            do i = 1, config%n_flags
                context%flags = context%flags//' '//trim(config%flags(i))
            end do
        end if
        call fs_find_executable('gfortran', compiler_path, found)
        memo_hit = .false.
        if (found .and. present(reuse_probe)) then
            if (reuse_probe) call compiler_memo_load('gfortran', output_line, memo_hit)
        end if
        if (.not. found) then
            context%toolchain = 'gfortran-unresolved'
        else if (memo_hit) then
            context%toolchain = trim(compiler_path)//':'//trim(output_line)
        else
            call make_tmpfile('fo-gremlin-compiler', log_file)
            packed = ''
            n_args = 0
            output_line = ''
            call argv_push(packed, n_args, trim(compiler_path))
            call argv_push(packed, n_args, '--version')
            call process_start_argv_logged(project_dir, packed, n_args, log_file, i, exitcode)
            if (exitcode == 0) then
                call context_process_wait_bounded(i, 10, exitcode)
                if (exitcode == 0) then
                    call read_first_line(log_file, output_line)
                    context%toolchain = trim(compiler_path)//':'//trim(output_line)
                else
                    context%toolchain = trim(compiler_path)//':version-unavailable'
                end if
            else
                context%toolchain = trim(compiler_path)//':version-unavailable'
            end if
            call delete_tmpfile(log_file)
        end if
        call append_environment_value(context%environment, 'FC')
        call append_environment_value(context%environment, 'FO_FC')
        call append_environment_value(context%environment, 'FFLAGS')
        call append_environment_value(context%environment, 'FPM_FC')
        call append_environment_value(context%environment, 'FPM_FFLAGS')
        call append_environment_value(context%environment, 'FO_FPM_CONFIG_FILE')
        call append_environment_value(context%environment, 'LIBRARY_PATH')
        call append_environment_value(context%environment, 'OMP_NUM_THREADS')
        ! These change the compiled code of the tests, as the compile key
        ! and the build stamp know.
        call append_environment_value(context%environment, 'FO_CACHE_RELOCATABLE')
        call append_environment_value(context%environment, 'CPATH')
        call append_environment_value(context%environment, 'C_INCLUDE_PATH')
        call append_environment_value(context%environment, 'COMPILER_PATH')
        call append_environment_value(context%environment, 'GCC_EXEC_PREFIX')
        call append_environment_value(context%environment, 'MACOSX_DEPLOYMENT_TARGET')
        ! Tests run the fo these name, which need not be the running driver.
        call append_driver_value(context%environment, 'FO')
        call append_driver_value(context%environment, 'FO_BIN')
    end subroutine capture_toolchain

    subroutine capture_context(project_dir, context, ierr, message)
        character(len=*), intent(in) :: project_dir
        type(generation_context_t), intent(out) :: context
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        character(len=PATH_LEN) :: command_path
        character(len=:), allocatable :: packed
        character(len=PATH_LEN) :: log_file, output_line
        character(len=128) :: base_commit
        character(len=131072) :: git_status
        character(len=256) :: fingerprint
        integer(c_long_long) :: tree_sum, tree_mixed, tree_count
        integer :: i, n_args
        integer :: git_exit
        logical :: found, git_found, fingerprint_ok

        call capture_toolchain(project_dir, context, ierr, message)
        if (ierr /= 0) return
        context%base_commit = ''
        context%patch_digest = ''
        call make_tmpfile('fo-gremlin-git-head', log_file)
        call fs_find_executable('git', command_path, found)
        git_found = found
        if (found) then
            packed = ''
            n_args = 0
            output_line = ''
            call argv_push(packed, n_args, trim(command_path))
            call argv_push(packed, n_args, 'rev-parse')
            call argv_push(packed, n_args, 'HEAD')
            call process_start_argv_logged(project_dir, packed, n_args, log_file, &
                i, git_exit)
            if (git_exit == 0) call context_process_wait_bounded(i, 10, git_exit)
            if (git_exit == 0) then
                call read_first_line(log_file, output_line)
                base_commit = trim(output_line)
            else
                base_commit = 'unavailable'
            end if
        else
            base_commit = 'unavailable'
        end if
        call delete_tmpfile(log_file)
        context%base_commit = trim(base_commit)
        call fs_tree_fingerprint(project_dir, .true., tree_sum, tree_mixed, &
            tree_count, fingerprint_ok)
        if (fingerprint_ok) then
            write (fingerprint, '(i0,":",i0,":",i0)') tree_sum, tree_mixed, tree_count
        else
            fingerprint = 'fingerprint-unavailable'
        end if
        git_status = ''
        call make_tmpfile('fo-gremlin-git-diff', log_file)
        if (git_found) then
            packed = ''
            n_args = 0
            output_line = ''
            call argv_push(packed, n_args, trim(command_path))
            call argv_push(packed, n_args, 'diff')
            call argv_push(packed, n_args, '--binary')
            call argv_push(packed, n_args, 'HEAD')
            call process_start_argv_logged(project_dir, packed, n_args, log_file, &
                i, git_exit)
            if (git_exit == 0) call context_process_wait_bounded(i, 20, git_exit)
            if (git_exit == 0) then
                call read_text_file(log_file, git_status)
                context%patch_digest = context_text_digest(trim(git_status)//'|'//trim(fingerprint))
            else
                context%patch_digest = context_text_digest('git-diff-unavailable|'//trim(fingerprint))
            end if
        else
            context%patch_digest = context_text_digest('git-unavailable|'//trim(fingerprint))
        end if
        call delete_tmpfile(log_file)
    end subroutine capture_context

    subroutine append_environment_value(environment, name)
        character(len=:), allocatable, intent(inout) :: environment
        character(len=*), intent(in) :: name
        character(len=512) :: value
        integer :: length, status

        value = ''
        call get_environment_variable(name, value, length, status)
        if (status /= 0 .or. length <= 0) return
        if (len_trim(environment) > 0) environment = trim(environment)//';'
        environment = trim(environment)//trim(name)//'='//value(:min(length, len(value)))
    end subroutine append_environment_value

    subroutine append_driver_value(environment, name)
        !! A driver path set in the environment, by its content.
        character(len=:), allocatable, intent(inout) :: environment
        character(len=*), intent(in) :: name
        character(len=4096) :: value, self
        character(len=64) :: digest
        integer :: length, status, ierr
        logical :: found

        call get_environment_variable(name, value, length, status)
        if (status /= 0 .or. length <= 0) return
        call process_self_executable(self, found)
        if (found .and. trim(value) == trim(self)) then
            ! The driver digest already keys the running image.
            digest = 'self'
        else
            call sha256_file(trim(value), digest, ierr)
            if (ierr /= 0) digest = 'unreadable'
        end if
        if (len_trim(environment) > 0) environment = trim(environment)//';'
        environment = trim(environment)//trim(name)//'='//trim(value)//'@'//trim(digest)
    end subroutine append_driver_value

    subroutine context_cancel_owned_process(pid, ierr)
        integer, intent(in) :: pid
        integer, intent(out) :: ierr
        integer :: attempt, exitcode
        logical :: done

        ierr = 0
        if (pid <= 0) return
        do attempt = 1, 3
            call process_cancel_pid(pid, ierr)
            if (ierr == 0) return
            call process_poll_pid(pid, done, exitcode)
            if (done) then
                ierr = 0
                return
            end if
            call fs_sleep_ms(50)
        end do
    end subroutine context_cancel_owned_process

    subroutine context_process_wait_bounded(pid, timeout_seconds, exitcode)
        integer, intent(in) :: pid, timeout_seconds
        integer, intent(out) :: exitcode
        integer :: cancel_status, pause_ms
        logical :: done
        real(dp) :: started

        ! Probes end within milliseconds; a fixed long pause would dominate them.
        pause_ms = 1
        call context_clock_seconds(started)
        do
            call process_poll_pid(pid, done, exitcode)
            if (done) return
            if (context_elapsed_seconds(started) >= real(timeout_seconds, dp)) then
                call context_cancel_owned_process(pid, cancel_status)
                if (cancel_status == 0) then
                    exitcode = 124
                else
                    exitcode = 125
                end if
                return
            end if
            call fs_sleep_ms(pause_ms)
            pause_ms = min(2*pause_ms, 50)
        end do
    end subroutine context_process_wait_bounded

    subroutine context_clock_seconds(seconds)
        real(dp), intent(out) :: seconds
        integer(int64) :: count, rate

        call system_clock(count=count, count_rate=rate)
        seconds = 0.0_dp
        if (rate > 0_int64) seconds = real(count, dp)/real(rate, dp)
    end subroutine context_clock_seconds

    real(dp) function context_elapsed_seconds(started)
        real(dp), intent(in) :: started
        real(dp) :: now

        call context_clock_seconds(now)
        context_elapsed_seconds = max(0.0_dp, now - started)
    end function context_elapsed_seconds

    function context_text_digest(text) result(digest)
        character(len=*), intent(in) :: text
        character(len=HASH_LEN) :: digest
        character(len=:), allocatable :: parts(:)

        allocate (character(len=max(1, len(text))) :: parts(1))
        parts(1) = text
        digest = cache_digest(parts, 1)
    end function context_text_digest

    subroutine read_first_line(path, line)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: line
        integer :: unit, ios

        line = ''
        open (newunit=unit, file=trim(path), status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) line
        close (unit)
        if (ios /= 0) line = ''
    end subroutine read_first_line
end module fo_gremlin_context
