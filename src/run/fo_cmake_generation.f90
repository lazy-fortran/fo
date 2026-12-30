module fo_cmake_generation
    !! Delegated CMake generation capture. CMake and CTest own configuration
    !! and registered-test semantics; no FPM manifest or source scanner is used.
    use fo_build_backend, only: backend_t, cmake_configure
    use fo_cmake_context, only: cmake_context_build_path, cmake_context_t, &
        cmake_context_read_reply, cmake_context_init, cmake_context_adopt_query, &
        CMAKE_EXTERNAL_BUILD_DIR
    use fo_cmake_native_config, only: native_cmake_selected, native_cmake_configure
    use fo_cmake_native_model, only: cm_plan_t
    use fo_cmake_native_snapshot, only: native_snapshot_write
    use fo_input_inventory, only: input_inventory_t, input_inventory_discover_cmake, &
        input_inventory_cmake_reference, input_inventory_cmake_missing_include, &
        input_inventory_cmake_include_search, input_inventory_cmake_provider_file
    use fo_fs, only: fs_make_dir, fs_write_text, fs_collect_files, fs_remove_tree, &
        fs_realpath, fs_canonical_path, fs_path_is_absolute, fs_parent_path, &
        fs_dir_entry_count, fs_find_executable
    use fo_util, only: make_tmpfile, delete_tmpfile, read_text_file, &
        read_text_file_alloc
    use fo_dep_resolve, only: normalize_path
    use fo_reserve, only: reserve
    use fo_cache, only: cache_digest, HASH_LEN
    use fo_process, only: argv_push, process_run_argv_logged
    use fo_cmake_model, only: cmake_model_load_cases, cmake_plan_load, &
        cmake_plan_t, cmake_split_fragment
    use fortstd_string, only: string_t
    use fortsched_action_result_store, only: action_result_file_mode, ACTION_RESULT_OK
    use fo_project_model, only: project_model_t, model_init
    use fortstd_json_parse, only: json_parser_t, json_event_t, json_parser_init_strict, &
        json_parser_next, JSON_KEY, JSON_STRING, JSON_BOOL, JSON_INTEGER, JSON_ERROR, &
        JSON_END_OF_INPUT, &
        JSON_ARRAY_START, JSON_ARRAY_END, JSON_OBJECT_START, JSON_OBJECT_END
    implicit none
    private
    integer, parameter :: PATH_LEN = 4096
    type :: path_alias_t
        character(:), allocatable :: authored, replacement
    end type path_alias_t
    public :: cmake_capture_inventory, cmake_registered_names, cmake_capture_cleanup
    public :: cmake_stage_git, cmake_populated_dependency_args
    public :: cmake_capture_private_build
    public :: cmake_unpopulated_dependency, cmake_cache_compiler_args
contains
    subroutine cmake_capture_private_build(backend, build_root, ierr, message)
        !! Treat an explicit caller tree as a configuration seed, never a write target.
        type(backend_t), intent(inout) :: backend
        character(len=*), intent(in) :: build_root
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(:), allocatable :: caller, project, cache, line, key, kind, value
        character(:), allocatable :: script, generator, home, populated, private_build
        character(:), allocatable :: arguments(:), previous_seed, help, pending_help
        type(string_t), allocatable :: words(:)
        integer :: cursor, count, i, width, old_count, unit, n_roots, equals
        character(len=PATH_LEN), allocatable :: source_roots(:)
        logical :: exists, source_key

        ierr = 0
        message = ''
        ! Native capture retains a relocatable build directory.
        if (native_cmake_selected(backend%project_dir)) return
        if (allocated(backend%cmake%extra_args)) then
            do i = 1, size(backend%cmake%extra_args)
                value = backend%cmake%extra_args(i)
                if (index(value, '-B') == 1 .or. index(value, '-S') == 1 .or. &
                    index(value, '-H') == 1 .or. index(value, '--preset') == 1 .or. &
                    index(value, '--build') == 1 .or. index(value, '--install') == 1 .or. &
                    index(value, '-P') == 1 .or. index(value, '-E') == 1 .or. &
                    index(value, '--workflow') == 1) then
                    ierr = 1
                    message = 'resident CMake arguments cannot override configure location or mode'
                    return
                end if
            end do
        end if
        caller = fs_canonical_path(cmake_context_build_path(backend%cmake))
        project = fs_canonical_path(backend%project_dir)
        if (caller == project) then
            ierr = 1
            message = 'resident CMake requires an out-of-source build directory'
            return
        end if
        private_build = trim(build_root)
        if (.not. fs_path_is_absolute(private_build)) &
            private_build = backend%cmake%source_root//'/'//private_build
        script = ''
        generator = ''
        n_roots = 0
        call reserve(source_roots, 0)
        inquire(file=caller//'/CMakeCache.txt', exist=exists)
        if (exists) then
            call read_text_file_alloc(caller//'/CMakeCache.txt', cache, ierr)
            if (ierr /= 0) then
                message = 'cannot read caller CMake cache'
                return
            end if
            home = ''
            cursor = 1
            do while (next_cache_line(cache, cursor, line))
                call cache_entry(line, key, kind, value)
                if (key == 'CMAKE_HOME_DIRECTORY') home = fs_canonical_path(value)
                if (key == 'CMAKE_GENERATOR') generator = value
            end do
            if (home /= project) then
                ierr = 1
                message = 'caller CMake cache does not belong to this project'
                return
            end if
            call cmake_populated_dependency_args(caller, private_build//'/_deps', &
                populated, ierr, message)
            if (ierr /= 0) return
            call cmake_split_fragment(populated, words, count)
            do i = 1, count
                if (index(words(i)%s, '-DFETCHCONTENT_SOURCE_DIR_') /= 1) cycle
                equals = index(words(i)%s, '=')
                if (equals == 0) cycle
                n_roots = n_roots + 1
                call reserve(source_roots, n_roots)
                source_roots(n_roots) = words(i)%s(equals + 1:)
            end do
            cursor = 1
            do while (next_cache_line(cache, cursor, line))
                call cache_entry(line, key, kind, value)
                source_key = .false.
                if (len(key) > 11) source_key = key(len(key) - 10:) == '_SOURCE_DIR'
                if (len(key) > 6) then
                    if (key(len(key) - 5:) == '_BUILD') source_key = .true.
                end if
                if (.not. source_key .or. len_trim(value) == 0) cycle
                if (any(source_roots(:n_roots) == value)) cycle
                n_roots = n_roots + 1
                call reserve(source_roots, n_roots)
                source_roots(n_roots) = value
            end do
            cursor = 1
            pending_help = ''
            do while (next_cache_line(cache, cursor, line))
                if (index(line, '//') == 1) then
                    if (len(pending_help) > 0) pending_help = pending_help//new_line('a')
                    pending_help = pending_help//line(3:)
                    cycle
                end if
                help = pending_help
                pending_help = ''
                call cache_entry(line, key, kind, value)
                if (len(key) == 0) cycle
                source_key = .false.
                if (len(key) > 11) source_key = key(len(key) - 10:) == '_SOURCE_DIR'
                if (len(key) > 6) then
                    if (key(len(key) - 5:) == '_BUILD') source_key = .true.
                end if
                if (kind == 'STATIC' .and. source_key) kind = 'PATH'
                if (kind == 'UNINITIALIZED') kind = 'STRING'
                if (kind /= 'BOOL' .and. kind /= 'STRING' .and. kind /= 'PATH' .and. &
                    kind /= 'FILEPATH') cycle
                if (key == 'FETCHCONTENT_BASE_DIR') cycle
                if (key == 'CMAKE_MAKE_PROGRAM' .and. &
                    len_trim(backend%cmake%generator) > 0 .and. &
                    backend%cmake%generator /= generator) cycle
                if (.not. source_key) call seed_build_paths(value, caller, private_build, &
                    source_roots(:n_roots))
                script = script//'set('//key//' "'//cmake_quote(value, literal=.true.)// &
                    '" CACHE '//kind//' "'//cmake_quote(help, literal=.true.)// &
                    '" FORCE)'//new_line('a')
            end do
            old_count = 0
            width = 1
            if (allocated(backend%cmake%extra_args)) then
                old_count = size(backend%cmake%extra_args)
                width = len(backend%cmake%extra_args)
            end if
            do i = 1, count
                width = max(width, len(words(i)%s))
            end do
            allocate(character(len=width) :: arguments(count + old_count))
            do i = 1, count
                arguments(i) = words(i)%s
            end do
            if (old_count > 0) arguments(count + 1:) = backend%cmake%extra_args
            call move_alloc(arguments, backend%cmake%extra_args)
        end if
        if (len_trim(backend%cmake%generator) == 0) backend%cmake%generator = generator
        script = script//'set(FETCHCONTENT_BASE_DIR "'// &
            cmake_quote(private_build//'/_deps', literal=.true.)// &
            '" CACHE PATH "private dependency builds" FORCE)'//new_line('a')
        call read_text_file_alloc(private_build//'/fo-capture-seed.cmake', previous_seed, ierr)
        backend%cmake%capture_preload_changed = ierr /= 0
        if (ierr == 0) backend%cmake%capture_preload_changed = previous_seed /= script
        call fs_make_dir(private_build, ierr)
        if (ierr == 0) then
            open(newunit=unit, file=private_build//'/fo-capture-seed.cmake', &
                status='replace', action='write', iostat=ierr)
            if (ierr == 0) then
                write(unit, '(a)', advance='no', iostat=ierr) script
                close(unit)
            end if
        end if
        if (ierr /= 0) then
            message = 'cannot write private CMake capture seed'
            return
        end if
        backend%cmake%build_root = private_build
        backend%cmake%capture_preload = private_build//'/fo-capture-seed.cmake'
    end subroutine cmake_capture_private_build

    subroutine seed_build_paths(value, caller, private_build, source_roots)
        character(:), allocatable, intent(inout) :: value
        character(len=*), intent(in) :: caller, private_build, source_roots(:)
        integer :: start, at, i, length
        logical :: source_path

        start = 1
        do
            at = index(value(start:), caller)
            if (at == 0) return
            at = at + start - 1
            source_path = .false.
            do i = 1, size(source_roots)
                length = len_trim(source_roots(i))
                if (length < len(caller) .or. at + length - 1 > len(value)) cycle
                if (value(at:at + length - 1) /= trim(source_roots(i))) cycle
                if (at + length <= len(value)) then
                    if (scan(value(at + length:at + length), '/; '//'"'//"'") == 0) cycle
                end if
                source_path = .true.
                exit
            end do
            if (.not. source_path .and. at + len(caller) <= len(value)) &
                source_path = scan(value(at + len(caller):at + len(caller)), &
                    '/; '//'"'//"'") == 0
            if (source_path) then
                start = at + len(caller)
            else
                value = value(:at - 1)//private_build//value(at + len(caller):)
                start = at + len(private_build)
            end if
            if (start > len(value)) return
        end do
    end subroutine seed_build_paths

    subroutine cmake_capture_inventory(backend, inventory, ierr, message, flags, &
            configured)
        type(backend_t), intent(inout) :: backend
        !! Configure flags of the tree (default none): the same as the loaded
        !! model's, so capturing never reconfigures a profiled tree.
        character(len=*), intent(in), optional :: flags
        !! The caller configured the tree with these flags and this backend
        !! (its File API reply is current): capture does not configure again.
        logical, intent(in), optional :: configured
        type(input_inventory_t), intent(out) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=PATH_LEN), allocatable :: roots(:), bundles(:)
        character(len=256), allocatable :: labels(:), names(:)
        character(len=PATH_LEN) :: log_file, metadata_dir, normalized
        character(len=HASH_LEN) :: digest
        character(len=:), allocatable :: cache_text
        character(:), allocatable :: line, key, kind, value, script, rewritten
        character(:), allocatable :: help, pending_help
        character(:), allocatable :: digest_parts(:)
        character(:), allocatable :: generator, detail
        type(path_alias_t), allocatable :: aliases(:)
        type(cmake_plan_t) :: link_plan
        type(string_t), allocatable :: implicit_link_dirs(:)
        integer :: n_roots, cursor, i, cleanup_status, pass
        logical :: exists, source_key, provider, physical
        logical :: reuse, library_hint, ninja_found, generator_changed
        character(len=PATH_LEN) :: ninja_path
        character(len=PATH_LEN) :: project_path, build_path, fetchcontent_base
        character(:), allocatable :: recorded_build, sdk_frameworks

        ierr = 1
        message = ''
        if (native_cmake_selected(backend%project_dir)) then
            call native_capture_inventory(backend, inventory, ierr, message)
            return
        end if
        if (.not. backend%cmake%valid) then
            message = backend%cmake%error
            return
        end if
        if (backend%cmake%build_root(1:1) == '/' .and. &
            len_trim(backend%cmake%configure_preset) > 0) then
            ! The preset, not the generation, chooses its binaryDir.
            message = 'resident CMake requires a relocatable preset build directory'
            return
        end if
        reuse = .false.
        if (present(configured)) reuse = configured
        if (reuse) call cmake_context_adopt_query(backend%cmake)
        if (.not. reuse) then
            call make_tmpfile('fo-cmake-capture-configure', log_file)
            if (present(flags)) then
                call cmake_configure(backend%cmake, flags, log_file, ierr)
            else
                call cmake_configure(backend%cmake, '', log_file, ierr)
            end if
            if (ierr /= 0) then
                message = 'CMake configuration failed during generation capture; '// &
                    'diagnostic: '//trim(log_file)
                return
            end if
            call delete_tmpfile(log_file)
        end if
        call read_text_file_alloc(cmake_context_build_path(backend%cmake)// &
            '/CMakeCache.txt', cache_text, ierr)
        if (ierr /= 0 .or. len_trim(cache_text) == 0) then
            ierr = 1
            message = 'configured CMake cache is unavailable'
            return
        end if
        call fs_realpath(backend%project_dir, project_path, physical)
        if (.not. physical) then
            ierr = 1
            message = 'CMake project root is unavailable'
            return
        end if
        call canonical_directory(cmake_context_build_path(backend%cmake), build_path)
        call generation_build_directory(backend%cmake%build_root, trim(project_path), &
            trim(build_path), recorded_build, ierr, message)
        if (ierr /= 0) return
        fetchcontent_base = trim(build_path)//'/_deps'
        n_roots = 0
        call reserve(roots, 0)
        call reserve(bundles, 0)
        call reserve(labels, 0)
        call reserve(names, 0)
        generator = ''
        cursor = 1
        do while (next_cache_line(cache_text, cursor, line))
            call cache_entry(line, key, kind, value)
            if (key == 'FETCHCONTENT_BASE_DIR') &
                call canonical_directory(value, fetchcontent_base)
            if (key == 'CMAKE_GENERATOR') generator = value
        end do
        ! The replay overrides FETCHCONTENT_SOURCE_DIR_<declared name>. A
        ! dependency's project() may cache <other>_SOURCE_DIR for the same
        ! root (abseil-cpp as absl), so declared names claim roots first.
        do pass = 1, 2
            cursor = 1
            do while (next_cache_line(cache_text, cursor, line))
                call cache_entry(line, key, kind, value)
                if (len(key) == 0) cycle
                if ((index(key, 'FETCHCONTENT_SOURCE_DIR_') == 1) .neqv. (pass == 1)) cycle
                if (pass == 1 .and. len(value) == 0 .and. len(key) > 24) &
                    value = trim(fetchcontent_base)//'/'//lower(key(25:))//'-src'
                if (len(value) == 0) cycle
                provider = .false.
                if (len(key) > 6) then
                    if (key(len(key) - 5:) == '_BUILD') then
                        inquire(file=value//'/CMakeCache.txt', exist=provider)
                    end if
                end if
                source_key = index(key, 'FETCHCONTENT_SOURCE_DIR_') == 1 .or. provider
                if (len(key) > 11) then
                    if (key(len(key) - 10:) == '_SOURCE_DIR') source_key = .true.
                end if
                if (.not. source_key) cycle
                call canonical_directory(value, normalized)
                if (trim(normalized) == trim(project_path)) cycle
                inquire (file=trim(normalized)//'/CMakeLists.txt', exist=exists)
                ! Populated FetchContent sources may be consumed without a subproject.
                if (.not. exists) inquire (file=trim(normalized), exist=exists)
                if (.not. exists) cycle
                if (provider) then
                    key = 'provider-'//key
                else if (index(key, 'FETCHCONTENT_SOURCE_DIR_') == 1) then
                    key = key(25:)
                else
                    key = key(:len(key) - 11)
                end if
                call add_source(normalized, key, n_roots, roots, bundles, labels, &
                    names, ierr, message, provider)
                if (ierr /= 0) return
            end do
        end do
        ! Populate without add_subdirectory does not create a cached
        ! <name>_SOURCE_DIR. Freeze the populated roots actually used by targets.
        call capture_populated_sources(backend, fetchcontent_base, n_roots, &
            roots, bundles, labels, names, ierr, message)
        if (ierr /= 0) return
        sdk_frameworks = ''
        call validate_cmake_paths(backend, roots, ierr, message, &
            n_roots=n_roots, bundles=bundles, labels=labels, names=names, &
            sdk_frameworks=sdk_frameworks)
        if (ierr /= 0) return
        ! Authored modules and declared source roots can be siblings
        ! of a standalone subproject. Preserve their relative source paths.
        normalized = project_path(:index(trim(project_path), '/', back=.true.) - 1)
        do i = 1, n_roots
            if (index(labels(i), 'cmake-module:') /= 1 .and. &
                index(labels(i), 'cmake-dependency:') /= 1) cycle
            if (.not. inside(roots(i), normalized)) cycle
            if (inside(roots(i), project_path)) cycle
            bundles(i) = roots(i)(len_trim(normalized) + 2:)
        end do
        call capture_path_aliases(cache_text, trim(project_path), trim(build_path), &
            roots(:n_roots), bundles(:n_roots), aliases, ierr, message)
        if (ierr /= 0) return
        call compiler_implicit_directories(backend%cmake, 'linkDirectories', &
            implicit_link_dirs, ierr, message)
        if (ierr /= 0) return
        if (size(implicit_link_dirs) > 0) then
            call cmake_plan_load(backend%cmake, link_plan, detail)
            if (len(detail) > 0) then
                ierr = 1
                message = detail
                return
            end if
        end if
        generator_changed = .false.
        if (len_trim(backend%cmake%generator) == 0 .and. &
            len_trim(backend%cmake%configure_preset) == 0) then
            call fs_find_executable('ninja', ninja_path, ninja_found)
            if (ninja_found) then
                generator_changed = generator /= 'Ninja'
                generator = 'Ninja'
            end if
        end if
        script = '# Frozen declared CMake configuration; generated by Fo.'// &
            new_line('a')
        cursor = 1
        pending_help = ''
        do while (next_cache_line(cache_text, cursor, line))
            ! CMake wraps help comments without adding a separator; an explicit
            ! //\n continuation represents an original newline instead.
            if (index(line, '//') == 1) then
                if (index(line, '//'//achar(92)//'n') == 1) then
                    pending_help = pending_help//new_line('a')//line(5:)
                else
                    pending_help = pending_help//line(3:)
                end if
                cycle
            end if
            help = pending_help
            pending_help = ''
            call cache_entry(line, key, kind, value)
            if (len(key) == 0) cycle
            if (generator_changed .and. key == 'CMAKE_MAKE_PROGRAM') cycle
            ! Untyped -D overrides remain values to replay. CMake's cache
            ! setter defaults an unspecified type to STRING, not UNINITIALIZED.
            if (kind == 'UNINITIALIZED') kind = 'STRING'
            ! CMake replaces its own compiler help on an untyped -D update.
            ! Keep custom cache documentation, including custom compiler help.
            if (len(key) > 15) then
                if (key(:6) == 'CMAKE_' .and. &
                    key(len(key) - 8:) == '_COMPILER') then
                    if (help == 'No help, variable specified on the command line.' .or. &
                        help == 'Full path to the compiler used for language '// &
                        '<LANG>. Set by CMake during compiler detection on the '// &
                        'first configure; users may override on the command '// &
                        'line to select a specific toolchain.') &
                        help = key(7:len(key) - 9)//' compiler'
                end if
            end if
            ! project() changes a dependency's authored PATH cache entry to
            ! STATIC. Replay only source roots already captured as dependencies.
            if (kind == 'STATIC') then
                source_key = .false.
                if (len(key) > 11) then
                    if (key(len(key) - 10:) == '_SOURCE_DIR') then
                        call canonical_directory(value, normalized)
                        do i = 1, n_roots
                            if (index(labels(i), 'cmake-dependency:') /= 1) cycle
                            if (trim(normalized) /= trim(roots(i))) cycle
                            source_key = .true.
                            value = trim(normalized)
                            exit
                        end do
                    end if
                end if
                if (.not. source_key) cycle
                kind = 'PATH'
            end if
            if (kind /= 'BOOL' .and. kind /= 'STRING' .and. kind /= 'PATH' .and. &
                kind /= 'FILEPATH' .and. kind /= 'INTERNAL') cycle
            if (key == 'CMAKE_INSTALL_PREFIX') cycle
            if (index(key, 'CMAKE_FIND_PACKAGE_REDIRECTS_DIR') == 1) cycle
            if (kind == 'PATH' .and. fs_path_is_absolute(value)) then
                call canonical_directory(value, normalized)
                do i = 1, n_roots
                    if (trim(normalized) /= trim(roots(i))) cycle
                    value = trim(normalized)
                    exit
                end do
            end if
            ! Installed package configs derive their SDK prefix from their own
            ! location. Keep that native hint; module/header fingerprints still
            ! guard the delegated SDK inputs before build and cached PASS reuse.
            library_hint = .false.
            if (kind == 'FILEPATH') then
                library_hint = native_library_hint(key, value, trim(project_path), &
                    trim(build_path), roots(:n_roots), labels(:n_roots), &
                    implicit_link_dirs, link_plan, normalized)
            end if
            if (library_hint) then
                rewritten = trim(normalized)
            else if (kind == 'PATH' .and. native_package_hint(key, value, &
                    trim(project_path), trim(build_path), roots(:n_roots), &
                    labels(:n_roots))) then
                rewritten = value
            else
                call relocate_value(value, trim(project_path), &
                    trim(build_path), roots(:n_roots), &
                    bundles(:n_roots), aliases, rewritten)
            end if
            ! Find-package results such as Python's headers are often INTERNAL.
            ! Keep only those internal paths pointing into captured headers;
            ! compiler and CMake implementation state remains delegated.
            if (kind == 'INTERNAL') then
                if (index(rewritten, '/dependencies/include-') == 0) cycle
            end if
            script = script//'set('//key//' "'//cmake_quote(rewritten)// &
                '" CACHE '//kind//' "'//cmake_quote(help, literal=.true.)// &
                '" FORCE)'//new_line('a')
        end do
        do i = 1, n_roots
            if (index(labels(i), 'cmake-dependency:') /= 1) cycle
            key = upper(trim(names(i)))
            script = script//'set(FETCHCONTENT_SOURCE_DIR_'//key// &
                ' "${CMAKE_CURRENT_LIST_DIR}/../../'//trim(bundles(i))// &
                '" CACHE PATH "frozen dependency" FORCE)'//new_line('a')
        end do
        ! A captured dependency closure must never redownload a different tree.
        script = script//'set(FETCHCONTENT_FULLY_DISCONNECTED ON CACHE BOOL '// &
            '"frozen dependency closure" FORCE)'//new_line('a')
        allocate (character(len=len(script)) :: digest_parts(1))
        digest_parts(1) = script
        digest = cache_digest(digest_parts, 1)
        call make_tmpfile('fo-cmake-context-'//digest(:16), log_file)
        metadata_dir = trim(log_file)//'.dir'
        call delete_tmpfile(log_file)
        call fs_make_dir(metadata_dir)
        call capture_provider_metadata(roots(:n_roots), names(:n_roots), &
            labels(:n_roots), metadata_dir, ierr, message)
        if (ierr /= 0) then
            call fs_remove_tree(metadata_dir, cleanup_status)
            return
        end if
        call capture_project_git(trim(project_path), metadata_dir, script, ierr, message)
        if (ierr /= 0) then
            call fs_remove_tree(metadata_dir, cleanup_status)
            return
        end if
        call fs_write_text(trim(metadata_dir)//'/cache.cmake', script)
        call fs_write_text(trim(metadata_dir)//'/generator.txt', generator)
        call fs_write_text(trim(metadata_dir)//'/build-directory.txt', recorded_build)
        if (len(sdk_frameworks) > 0) &
            call fs_write_text(trim(metadata_dir)//'/sdk-frameworks.txt', sdk_frameworks)
        call input_inventory_discover_cmake(backend%project_dir, roots(:n_roots), &
            bundles(:n_roots), labels(:n_roots), trim(metadata_dir), inventory, &
            ierr, message, freeze_inputs=.true.)
        if (ierr == 0) call capture_provider_link_inputs(backend, inventory, &
            ierr, message)
        roots = roots(:n_roots)
        if (ierr == 0) call validate_cmake_paths(backend, roots, ierr, message, &
            inventory)
        if (ierr /= 0) call fs_remove_tree(trim(metadata_dir), cleanup_status)
    end subroutine cmake_capture_inventory

    subroutine capture_provider_link_inputs(backend, inventory, ierr, message)
        type(backend_t), intent(inout) :: backend
        type(input_inventory_t), intent(inout) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(cmake_plan_t) :: plan
        type(string_t), allocatable :: words(:)
        character(:), allocatable :: detail, path
        integer :: i, j, k, n

        ierr = 0
        message = ''
        do i = 1, inventory%root_count
            if (index(inventory%roots(i)%canonical_alias, 'cmake-provider:') == 1) exit
        end do
        if (i > inventory%root_count) return
        call cmake_plan_load(backend%cmake, plan, detail)
        if (len(detail) > 0) then
            ierr = 1
            message = detail
            return
        end if
        do i = 1, size(plan%targets)
            do j = 1, plan%targets(i)%n_link
                if (plan%targets(i)%link_roles(j)%s /= 'libraries') cycle
                call cmake_split_fragment(plan%targets(i)%link_fragments(j)%s, words, n)
                do k = 1, n
                    path = words(k)%s
                    if (len(path) == 0) cycle
                    if (path(1:1) == '-') cycle
                    if (.not. fs_path_is_absolute(path)) &
                        path = plan%build_root//'/'//path
                    call input_inventory_cmake_provider_file(inventory, path, &
                        ierr, message)
                    if (ierr /= 0) return
                end do
            end do
        end do
    end subroutine capture_provider_link_inputs

    subroutine capture_populated_sources(backend, base, n, roots, bundles, &
            labels, names, ierr, message)
        type(backend_t), intent(in) :: backend
        character(len=*), intent(in) :: base
        integer, intent(inout) :: n
        character(len=*), allocatable, intent(inout) :: roots(:), bundles(:)
        character(len=*), allocatable, intent(inout) :: labels(:), names(:)
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=PATH_LEN), allocatable :: files(:)
        character(len=PATH_LEN) :: normalized, physical
        character(:), allocatable :: text, key, path, component
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        integer :: n_files, i, slash
        logical :: resolved
        allocate(character(len=1048576) :: text)
        ierr = 0
        message = ''
        call fs_collect_files(cmake_context_build_path(backend%cmake)// &
            '/.cmake/api/v1/reply', '', '.json', '', files, n_files, &
            recursive=.false.)
        if (n_files == 0) then
            ierr = 1
            message = 'CMake input metadata is unavailable'
            return
        end if
        do i = 1, n_files
            if (index(files(i), '/target-') == 0) cycle
            call read_text_file(trim(files(i)), text)
            call json_parser_init_strict(parser, trim(text))
            key = ''
            do
                call json_parser_next(parser, event)
                if (event%event_type == JSON_END_OF_INPUT) exit
                if (event%event_type == JSON_ERROR) then
                    ierr = 1
                    message = 'invalid CMake input metadata JSON'
                    return
                end if
                if (event%event_type == JSON_KEY) then
                    key = event%string_val
                    cycle
                end if
                if (event%event_type /= JSON_STRING .or. key /= 'path') cycle
                path = event%string_val
                if (len(path) == 0) cycle
                if (path(1:1) /= '/') path = backend%project_dir//'/'//path
                call normalize_path(path, normalized)
                call canonical_authored_path(normalized)
                if (.not. inside(normalized, base)) cycle
                if (len_trim(normalized) <= len_trim(base) + 1) cycle
                ! An include directory names the populated root itself.
                component = trim(normalized(len_trim(base) + 2:))
                slash = index(component, '/')
                if (slash > 0) component = component(:slash - 1)
                if (len(component) <= 4) cycle
                if (component(len(component) - 3:) /= '-src') cycle
                call fs_realpath(trim(base)//'/'//component, physical, resolved)
                if (.not. resolved) cycle
                call add_source(physical, component(:len(component) - 4), n, &
                    roots, bundles, labels, names, ierr, message, .false.)
                if (ierr /= 0) return
            end do
        end do
    end subroutine capture_populated_sources

    subroutine native_capture_inventory(backend, inventory, ierr, message)
        type(backend_t), intent(in) :: backend
        type(input_inventory_t), intent(out) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(cm_plan_t) :: plan
        character(:), allocatable :: text, path, git_script
        character(len=PATH_LEN) :: temporary, metadata, physical
        integer :: i, j, cleanup_status
        logical :: resolved
        call native_cmake_configure(backend%cmake, plan)
        ierr = 1
        message = plan%error
        if (len(plan%error) > 0) return
        if (backend%cmake%build_root(1:1) == '/' .or. &
            index(backend%cmake%build_root, ':') == 2) then
            message = 'native resident CMake requires a relocatable build directory'
            return
        end if
        call native_snapshot_write(backend%cmake, plan, text)
        call make_tmpfile('fo-native-cmake-context', temporary)
        metadata = trim(temporary)//'.dir'
        call delete_tmpfile(temporary)
        call fs_make_dir(trim(metadata))
        call fs_write_text(trim(metadata)//'/native-context.json', text)
        call fs_write_text(trim(metadata)//'/build-directory.txt', &
            backend%cmake%build_root)
        call fs_realpath(backend%project_dir, physical, resolved)
        if (resolved) then
            git_script = ''
            call capture_project_git(trim(physical), trim(metadata), git_script, &
                ierr, message)
            if (ierr /= 0) then
                call fs_remove_tree(trim(metadata), cleanup_status)
                return
            end if
        end if
        call input_inventory_discover_cmake(backend%project_dir, &
            [character(len=PATH_LEN) ::], [character(len=PATH_LEN) ::], &
            [character(len=256) ::], trim(metadata), inventory, ierr, message)
        if (ierr == 0) then
            do i = 1, size(plan%inputs)
                path = plan%inputs(i)%text
                call fs_realpath(path, physical, resolved)
                if (resolved) resolved = inventory_has_path(inventory, physical)
                if (.not. resolved) then
                    ierr = 1
                    message = 'native CMake: input is outside frozen inventory: '//path
                    exit
                end if
            end do
        end if
        if (ierr == 0) then
            do i = 1, size(plan%targets)
                do j = 1, size(plan%targets(i)%sources)
                    path = plan%targets(i)%sources(j)%text
                    call fs_realpath(path, physical, resolved)
                    if (resolved) resolved = inventory_has_path(inventory, physical)
                    if (.not. resolved) then
                        ierr = 1
                        message = 'native CMake: source is outside frozen inventory: '// &
                            path
                        exit
                    end if
                end do
                if (ierr /= 0) exit
            end do
        end if
        if (ierr /= 0) call fs_remove_tree(trim(metadata), cleanup_status)
    end subroutine native_capture_inventory

    subroutine git_command(directory, arguments, log_file, ierr)
        character(len=*), intent(in) :: directory, arguments(:), log_file
        integer, intent(out) :: ierr
        character(:), allocatable :: packed
        integer :: i, n_args
        n_args = 0
        call argv_push(packed, n_args, 'git')
        do i = 1, size(arguments)
            call argv_push(packed, n_args, trim(arguments(i)))
        end do
        call process_run_argv_logged(directory, packed, n_args, log_file, .false., &
            60, ierr)
    end subroutine git_command

    subroutine capture_git_repository(source, destination, log_file, ierr)
        character(len=*), intent(in) :: source, destination, log_file
        integer, intent(out) :: ierr
        character(len=PATH_LEN) :: arguments(11)
        arguments(1) = 'clone'
        arguments(2) = '--bare'
        arguments(3) = '--depth=1'
        arguments(4) = 'file://'//source
        arguments(5) = destination
        call git_command('.', arguments(:5), log_file, ierr)
        if (ierr /= 0) return
        ! Make captured Git storage deterministic while preserving decoded objects.
        ! Rebuild only the captured repository, never the live source.
        arguments = [character(len=PATH_LEN) :: '-c', 'pack.compression=6', &
            '-c', 'pack.indexVersion=2', 'repack', '-a', '-d', '-f', '-F', &
            '--window=0', '--threads=1']
        call git_command(destination, arguments, log_file, ierr)
        if (ierr /= 0) return
        arguments(1) = 'fsck'
        arguments(2) = '--full'
        call git_command(destination, arguments(:2), log_file, ierr)
    end subroutine capture_git_repository

    subroutine cmake_stage_git(source, snapshot, ierr, message)
        character(len=*), intent(in) :: source, snapshot
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(:), allocatable :: metadata, script
        integer :: unit, closed
        logical :: exists

        metadata = snapshot//'/.fo-cmake'
        inquire(file=metadata//'/project-git', exist=exists)
        if (exists) then
            ierr = 1
            message = 'staged path collides with owned Git provenance'
            return
        end if
        call fs_make_dir(metadata, ierr)
        if (ierr /= 0) return
        script = ''
        call capture_project_git(source, metadata, script, ierr, message)
        if (ierr /= 0 .or. len(script) == 0) return
        open(newunit=unit, file=snapshot//'/.git', status='new', iostat=ierr)
        if (ierr /= 0) return
        write(unit, '(a)', iostat=ierr) 'gitdir: .fo-cmake/project-git'
        close(unit, iostat=closed)
        if (ierr == 0) ierr = closed
    end subroutine cmake_stage_git

    subroutine cmake_populated_dependency_args(populated_build, target_base, &
            args, ierr, message)
        !! Reuse cache roots and the File API discovery used by frozen Gremlin
        !! generations, including populated dependencies without a subproject.
        character(len=*), intent(in) :: populated_build, target_base
        character(len=:), allocatable, intent(out) :: args
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(backend_t) :: backend
        character(len=PATH_LEN), allocatable :: roots(:), bundles(:)
        character(len=256), allocatable :: labels(:), names(:)
        character(len=:), allocatable :: cache, line, key, kind, value, base, name
        integer :: cursor, n, i, pass
        logical :: exists

        ierr = 0
        message = ''
        args = ''
        call read_text_file_alloc(trim(populated_build)//'/CMakeCache.txt', cache, ierr)
        if (ierr /= 0) return
        base = trim(populated_build)//'/_deps'
        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            if (key == 'FETCHCONTENT_BASE_DIR' .and. len_trim(value) > 0) &
                base = fs_canonical_path(value)
            if (key == 'CMAKE_HOME_DIRECTORY') backend%project_dir = value
        end do
        n = 0
        call reserve(roots, 0)
        call reserve(bundles, 0)
        call reserve(labels, 0)
        call reserve(names, 0)
        ! CMake caches FETCHCONTENT_SOURCE_DIR_<NAME> for every declared
        ! dependency, populated or not, so it names each one exactly; a
        ! <project>_SOURCE_DIR entry exists only when the dependency calls
        ! project(), possibly under another name. Declared names go first.
        do pass = 1, 2
            cursor = 1
            do while (next_cache_line(cache, cursor, line))
                call cache_entry(line, key, kind, value)
                if (index(key, 'FETCHCONTENT_SOURCE_DIR_') == 1) then
                    if (pass /= 1 .or. len(key) <= 24) cycle
                    name = key(25:)
                    if (len_trim(value) == 0) value = trim(base)//'/'//lower(name)//'-src'
                else
                    if (pass /= 2 .or. len_trim(value) == 0) cycle
                    if (len(key) <= 11) cycle
                    if (key(len(key) - 10:) /= '_SOURCE_DIR') cycle
                    if (.not. inside(value, base)) cycle
                    name = key(:len(key) - 11)
                    if (index(value(len_trim(base) + 2:), '/') /= 0) cycle
                end if
                inquire(file=value, exist=exists)
                if (.not. exists) cycle
                call add_source(value, name, n, roots, bundles, labels, names, &
                    ierr, message, .false.)
                if (ierr /= 0) return
            end do
        end do
        inquire(file=trim(populated_build)//'/.cmake/api/v1/reply', exist=exists)
        if (exists .and. len_trim(backend%project_dir) > 0) then
            call cmake_context_init(backend%cmake, backend%project_dir, &
                build_root=populated_build)
            call capture_populated_sources(backend, base, n, roots, bundles, &
                labels, names, ierr, message)
            if (ierr /= 0) return
        end if
        do i = 1, n
            value = trim(roots(i))
            if (scan(value, ';"'//achar(92)) /= 0) then
                ierr = 1
                message = 'unsupported character in dependency path: '//value
                return
            end if
            args = args//' "-DFETCHCONTENT_SOURCE_DIR_'//upper(trim(names(i)))// &
                '='//value//'"'
        end do
        if (n > 0) args = ' "-DFETCHCONTENT_BASE_DIR='//trim(target_base)//'"'//args
        args = args//cmake_cache_compiler_args(populated_build)
    end subroutine cmake_populated_dependency_args

    function cmake_cache_compiler_args(build_dir) result(args)
        !! A fresh configure would rerun CMake's compiler search, which can pick a
        !! different compiler than the one this project was configured with. The
        !! CC, CXX and FC environment, when set, keeps precedence.
        character(len=*), intent(in) :: build_dir
        character(len=:), allocatable :: args
        character(len=:), allocatable :: cache, line, key, kind, value, name
        integer :: cursor, i, ierr
        logical :: exists

        args = ''
        call read_text_file_alloc(trim(build_dir)//'/CMakeCache.txt', cache, ierr)
        if (ierr /= 0) return
        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            select case (key)
            case ('CMAKE_Fortran_COMPILER')
                name = 'FC'
            case ('CMAKE_C_COMPILER')
                name = 'CC'
            case ('CMAKE_CXX_COMPILER')
                name = 'CXX'
            case default
                cycle
            end select
            if (len_trim(value) == 0 .or. scan(value, ';"'//achar(92)) /= 0) cycle
            call get_environment_variable(name, length=i)
            if (i > 0) cycle
            ! A compiler removed since configuration (e.g. a toolchain upgrade)
            ! leaves CMake's own search as the only working choice.
            inquire(file=trim(value), exist=exists)
            if (.not. exists) cycle
            args = args//' "-D'//key//'='//trim(value)//'"'
        end do
    end function cmake_cache_compiler_args

    subroutine capture_project_git(source, metadata, script, ierr, message)
        character(len=*), intent(in) :: source, metadata
        character(:), allocatable, intent(inout) :: script
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=PATH_LEN) :: log_file, root, physical
        character(:), allocatable :: repository
        integer :: newline_at, status
        character(len=PATH_LEN) :: branch, arguments(4)
        logical :: unborn

        message = ''
        call make_tmpfile('fo-cmake-project-git', log_file)
        arguments(1) = 'rev-parse'
        arguments(2) = '--show-toplevel'
        call git_command(source, arguments(:2), log_file, ierr)
        if (ierr /= 0) then
            call delete_tmpfile(log_file)
            ierr = 0
            return
        end if
        call read_text_file(log_file, root)
        newline_at = index(root, new_line('a'))
        if (newline_at > 0) root = root(:newline_at - 1)
        call canonical_directory(trim(root), physical)
        root = physical
        if (trim(root) /= source) then
            call delete_tmpfile(log_file)
            ierr = 0
            return
        end if
        arguments(:3) = [character(len=PATH_LEN) :: 'rev-parse', '--verify', 'HEAD']
        call git_command(source, arguments(:3), log_file, status)
        unborn = status /= 0
        if (unborn) then
            arguments(:3) = [character(len=PATH_LEN) :: 'symbolic-ref', '-q', 'HEAD']
            call git_command(source, arguments(:3), log_file, ierr)
            if (ierr /= 0) return
            call read_text_file(log_file, branch)
            newline_at = index(branch, new_line('a'))
            if (newline_at > 0) branch = branch(:newline_at - 1)
            arguments = [character(len=PATH_LEN) :: &
                'show-ref', '--verify', '--quiet', trim(branch)]
            call git_command(source, arguments, log_file, status)
            if (status /= 1) then
                ierr = 1
                message = 'project Git HEAD is invalid'
                return
            end if
        end if
        repository = trim(metadata)//'/project-git'
        call capture_git_repository(source, repository, log_file, ierr)
        arguments(1) = 'config'
        arguments(2) = '--remove-section'
        arguments(3) = 'remote.origin'
        if (ierr == 0) call git_command(repository, arguments(:3), log_file, ierr)
        arguments(2) = 'core.bare'
        arguments(3) = 'false'
        if (ierr == 0) call git_command(repository, arguments(:3), log_file, ierr)
        arguments(2) = 'core.worktree'
        arguments(3) = '../..'
        if (ierr == 0) call git_command(repository, arguments(:3), log_file, ierr)
        arguments(1) = 'read-tree'
        arguments(2) = 'HEAD'
        if (unborn) arguments(2) = '--empty'
        if (ierr == 0) call git_command(repository, arguments(:2), log_file, ierr)
        if (unborn .and. ierr == 0) then
            arguments(:3) = [character(len=PATH_LEN) :: 'symbolic-ref', 'HEAD', trim(branch)]
            call git_command(repository, arguments(:3), log_file, ierr)
        end if
        if (ierr /= 0) then
            message = 'cannot freeze project Git build provenance; diagnostic: '// &
                trim(log_file)
            return
        end if
        call delete_tmpfile(log_file)
        script = script//'file(WRITE "${CMAKE_CURRENT_LIST_DIR}/../.git" '// &
            '"gitdir: .fo-cmake/project-git\n")'//new_line('a')
    end subroutine capture_project_git

    subroutine capture_provider_metadata(roots, names, labels, metadata, ierr, message)
        character(len=*), intent(in) :: roots(:), names(:), labels(:), metadata
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=1048576), allocatable :: cache
        character(len=PATH_LEN) :: log_file
        character(:), allocatable :: line, key, kind, value, source, frozen
        integer :: i, cursor

        allocate(cache)
        ierr = 0
        message = ''
        do i = 1, size(roots)
            if (index(labels(i), 'cmake-provider:') /= 1) cycle
            call read_text_file(trim(roots(i))//'/CMakeCache.txt', cache)
            source = ''
            cursor = 1
            do while (next_cache_line(cache, cursor, line))
                call cache_entry(line, key, kind, value)
                if (key == 'CMAKE_HOME_DIRECTORY') source = value
            end do
            if (len(source) == 0) then
                ierr = 1
                message = 'declared CMake build provider has no source provenance'
                return
            end if
            call fs_make_dir(trim(metadata)//'/provider-git')
            call make_tmpfile('fo-cmake-provider-git', log_file)
            call capture_git_repository(source, &
                trim(metadata)//'/provider-git/'//trim(names(i)), log_file, ierr)
            if (ierr /= 0) then
                message = 'cannot freeze Git source provenance for CMake provider; '// &
                    'diagnostic: '//trim(log_file)
                return
            end if
            call delete_tmpfile(log_file)
            frozen = ''
            cursor = 1
            do while (next_cache_line(cache, cursor, line))
                call cache_entry(line, key, kind, value)
                if (key == 'CMAKE_HOME_DIRECTORY') then
                    line = 'CMAKE_HOME_DIRECTORY:INTERNAL=.fo-cmake/provider-git/'// &
                        trim(names(i))
                end if
                frozen = frozen//line//new_line('a')
            end do
            call fs_make_dir(trim(metadata)//'/providers/'//trim(names(i)))
            call fs_write_text(trim(metadata)//'/providers/'//trim(names(i))// &
                '/CMakeCache.txt', frozen)
        end do
    end subroutine capture_provider_metadata

    subroutine cmake_capture_cleanup(inventory, ierr)
        type(input_inventory_t), intent(in) :: inventory
        integer, intent(out) :: ierr
        integer :: i
        ierr = 0
        do i = 1, inventory%root_count
            if (trim(inventory%roots(i)%canonical_alias) /= 'cmake-context') cycle
            call fs_remove_tree(trim(inventory%roots(i)%physical_path), ierr)
            return
        end do
    end subroutine cmake_capture_cleanup

    function cmake_unpopulated_dependency(build_dir) result(name)
        !! First declared FetchContent dependency of a configured build that has
        !! no source override and an empty or missing populated source, as an
        !! offline configure leaves it; '' when every dependency has a source.
        character(len=*), intent(in) :: build_dir
        character(len=:), allocatable :: name
        character(len=:), allocatable :: cache, line, key, kind, value, base
        integer :: cursor, ierr

        name = ''
        call read_text_file_alloc(trim(build_dir)//'/CMakeCache.txt', cache, ierr)
        if (ierr /= 0) return
        base = trim(build_dir)//'/_deps'
        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            if (key == 'FETCHCONTENT_BASE_DIR' .and. len_trim(value) > 0) base = value
        end do
        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            if (index(key, 'FETCHCONTENT_SOURCE_DIR_') /= 1 .or. len(key) <= 24) cycle
            if (len_trim(value) > 0) cycle
            if (fs_dir_entry_count(trim(base)//'/'//lower(key(25:))//'-src') > 0) cycle
            name = lower(key(25:))
            return
        end do
    end function cmake_unpopulated_dependency

    logical function next_cache_line(text, cursor, line) result(found)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: cursor
        character(:), allocatable, intent(out) :: line
        integer :: ending, n
        n = len_trim(text)
        found = cursor <= n
        line = ''
        if (.not. found) return
        ending = index(text(cursor:n), new_line('a'))
        if (ending == 0) then
            line = text(cursor:n)
            cursor = n + 1
        else
            line = text(cursor:cursor + ending - 2)
            cursor = cursor + ending
        end if
    end function next_cache_line

    subroutine cache_entry(line, key, kind, value)
        character(len=*), intent(in) :: line
        character(:), allocatable, intent(out) :: key, kind, value
        integer :: colon, equals
        key = ''
        kind = ''
        value = ''
        if (len(line) == 0) return
        if (line(1:1) == '#' .or. index(line, '//') == 1) return
        colon = index(line, ':')
        equals = index(line, '=')
        if (colon < 2 .or. equals <= colon) return
        key = line(:colon - 1)
        kind = line(colon + 1:equals - 1)
        value = line(equals + 1:)
    end subroutine cache_entry

    subroutine add_source(path, name, n, roots, bundles, labels, names, ierr, &
            message, provider)
        character(len=*), intent(in) :: path, name
        logical, intent(in) :: provider
        integer, intent(inout) :: n
        character(len=*), allocatable, intent(inout) :: roots(:), bundles(:)
        character(len=*), allocatable, intent(inout) :: labels(:), names(:)
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer :: i
        ierr = 0
        message = ''
        do i = 1, n
            if (trim(roots(i)) == trim(path)) return
        end do
        if (verify(name, 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ'// &
            '0123456789_-') /= 0) then
            ierr = 1
            message = 'unsupported CMake dependency name: '//name
            return
        end if
        n = n + 1
        call reserve(roots, n)
        call reserve(bundles, n)
        call reserve(labels, n)
        call reserve(names, n)
        roots(n) = path
        names(n) = name
        labels(n) = 'cmake-dependency:'//name
        bundles(n) = 'project/.fo-cmake/dependencies/'//name
        if (provider) then
            labels(n) = 'cmake-provider:'//name
            bundles(n) = 'project/.fo-cmake/providers/'//name
        end if
    end subroutine add_source

    subroutine capture_path_aliases(cache, project, build, roots, bundles, &
            aliases, ierr, message)
        character(len=*), intent(in) :: cache, project, build, roots(:), bundles(:)
        type(path_alias_t), allocatable, intent(out) :: aliases(:)
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(path_alias_t), allocatable :: grown(:)
        character(:), allocatable :: line, key, kind, value, path, prefix
        character(:), allocatable :: replacement
        character(len=PATH_LEN) :: physical
        integer :: cursor, first, last, at, i, j, position
        logical :: resolved

        ierr = 0
        message = ''
        allocate(aliases(0))
        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            if (kind /= 'PATH' .and. kind /= 'FILEPATH' .and. kind /= 'INTERNAL' .and. &
                key /= 'CMAKE_HOME_DIRECTORY') cycle
            first = 1
            do while (first <= len(value))
                last = index(value(first:), ';')
                if (last == 0) then
                    last = len(value) + 1
                else
                    last = first + last - 1
                end if
                path = value(first:last - 1)
                first = last + 1
                if (len(path) == 0) cycle
                if (path(1:1) /= '/' .or. index(path, '$') /= 0) cycle
                ! Probe directory prefixes, retaining the authored suffix. A
                ! known root may have aliases even when its suffix is absent.
                do at = len(path) + 1, 2, -1
                    if (at <= len(path)) then
                        if (path(at:at) /= '/') cycle
                    end if
                    prefix = path(:at - 1)
                    call fs_realpath(prefix, physical, resolved)
                    if (.not. resolved .or. trim(physical) == prefix) cycle
                    replacement = ''
                    if (trim(physical) == build) then
                        replacement = '${CMAKE_BINARY_DIR}'
                    else if (trim(physical) == project) then
                        replacement = '${CMAKE_CURRENT_LIST_DIR}/..'
                    else
                        do j = 1, size(roots)
                            if (trim(physical) /= trim(roots(j))) cycle
                            if (len_trim(bundles(j)) == 0) then
                                ierr = 1
                                message = 'captured CMake alias has no destination: '//prefix
                                return
                            end if
                            replacement = '${CMAKE_CURRENT_LIST_DIR}/../../'// &
                                trim(bundles(j))
                            exit
                        end do
                    end if
                    if (len(replacement) == 0) cycle
                    do i = 1, size(aliases)
                        if (aliases(i)%authored == prefix) exit
                    end do
                    if (i <= size(aliases)) cycle
                    ! Longer aliases must be replaced before their parents.
                    position = size(aliases) + 1
                    do i = 1, size(aliases)
                        if (len(aliases(i)%authored) >= len(prefix)) cycle
                        position = i
                        exit
                    end do
                    allocate(grown(size(aliases) + 1))
                    do i = 1, position - 1
                        grown(i) = aliases(i)
                    end do
                    grown(position)%authored = prefix
                    grown(position)%replacement = replacement
                    do i = position, size(aliases)
                        grown(i + 1) = aliases(i)
                    end do
                    call move_alloc(grown, aliases)
                end do
            end do
        end do
    end subroutine capture_path_aliases

    logical function native_package_hint(key, value, project, build, &
            roots, labels) result(native)
        character(len=*), intent(in) :: key, value, project, build, roots(:), labels(:)
        character(len=PATH_LEN) :: physical
        logical :: sdk
        character(len=:), allocatable :: package
        integer :: i, code

        native = .false.
        if (len(key) < 5 .or. len_trim(value) == 0) return
        if (key(len(key) - 3:) /= '_DIR') return
        if (len(key) > 11) then
            if (key(len(key) - 10:) == '_SOURCE_DIR') return
        end if
        if (inside(value, project) .or. inside(value, build)) return
        call canonical_directory(value, physical)
        sdk = .false.
        do i = 1, size(roots)
            if (.not. inside(trim(physical), trim(roots(i)))) cycle
            if (index(labels(i), 'cmake-module:') == 1 .or. &
                index(labels(i), 'cmake-include:') == 1) then
                sdk = .true.
            else
                ! Declared source providers keep their immutable relocation.
                return
            end if
        end do
        if (.not. sdk) return
        package = key(:len(key) - 4)
        inquire(file=trim(value)//'/'//package//'Config.cmake', exist=native)
        if (native) return
        do i = 1, len(package)
            code = iachar(package(i:i))
            if (code >= iachar('A') .and. code <= iachar('Z')) &
                package(i:i) = achar(code + iachar('a') - iachar('A'))
        end do
        inquire(file=trim(value)//'/'//package//'-config.cmake', exist=native)
    end function native_package_hint

    logical function native_library_hint(key, value, project, build, roots, labels, &
            implicit_dirs, plan, physical) result(native)
        !! Compiler SDK libraries remain native, not an include-tree snapshot.
        !! Their bytes/runtime closure remain the caller's SDK witness scope.
        character(len=*), intent(in) :: key, value, project, build, roots(:), labels(:)
        type(string_t), intent(in) :: implicit_dirs(:)
        type(cmake_plan_t), intent(in) :: plan
        character(len=*), intent(out) :: physical
        type(string_t), allocatable :: words(:)
        character(len=PATH_LEN) :: parent, authored_parent, operand
        character(:), allocatable :: path
        integer :: i, j, k, n, mode, status
        logical :: resolved, sdk

        native = .false.
        physical = ''
        if (.not. fs_path_is_absolute(value)) return
        if (inside(value, project) .or. inside(value, build)) return
        call fs_realpath(value, physical, resolved)
        if (.not. resolved) return
        if (trim(physical) == value) return
        if (inside(physical, project) .or. inside(physical, build)) return
        call fs_parent_path(value, parent)
        call fs_realpath(parent, authored_parent, resolved)
        if (.not. resolved) return
        sdk = .false.
        do i = 1, size(roots)
            if (.not. inside(value, roots(i)) .and. &
                .not. inside(authored_parent, roots(i)) .and. &
                .not. inside(physical, roots(i))) cycle
            if (index(labels(i), 'cmake-include:') == 1 .or. &
                index(labels(i), 'cmake-module:') == 1) then
                if (inside(value, roots(i)) .or. &
                    inside(authored_parent, roots(i))) sdk = .true.
            else
                ! Declared source/provider ownership always wins.
                return
            end if
        end do
        if (.not. sdk) return
        call fs_parent_path(trim(physical), parent)
        do i = 1, size(implicit_dirs)
            if (trim(parent) == implicit_dirs(i)%s) exit
        end do
        if (i > size(implicit_dirs)) return
        call action_result_file_mode(trim(physical), mode, status)
        if (status /= ACTION_RESULT_OK) return
        ! Find-package checks may link an SDK library only in try_compile.
        ! Such operands are absent from the final-target File API plan. Keep
        ! only library-typed cache hints after the same SDK ownership and
        ! exact implicit-directory checks used for final-target operands.
        if (configure_library_hint(key, trim(physical))) then
            native = .true.
            return
        end if
        do i = 1, size(plan%targets)
            do j = 1, plan%targets(i)%n_link
                if (plan%targets(i)%link_roles(j)%s /= 'libraries') cycle
                call cmake_split_fragment(plan%targets(i)%link_fragments(j)%s, words, n)
                do k = 1, n
                    path = words(k)%s
                    if (len(path) == 0) cycle
                    if (path(1:1) == '-') cycle
                    if (.not. fs_path_is_absolute(path)) &
                        path = plan%build_root//'/'//path
                    call fs_realpath(path, operand, resolved)
                    if (.not. resolved) cycle
                    if (trim(operand) /= trim(physical)) cycle
                    native = .true.
                    return
                end do
            end do
        end do
    end function native_library_hint

    logical function configure_library_hint(key, path) result(library)
        character(len=*), intent(in) :: key, path
        character(:), allocatable :: name, suffix
        integer :: last_slash, marker

        library = .false.
        marker = index(key, '_LIBRARY', back=.true.)
        if (marker == 0) return
        suffix = key(marker + len('_LIBRARY'):)
        if (suffix /= '' .and. suffix /= '_DEBUG' .and. suffix /= '_RELEASE') return
        last_slash = index(path, '/', back=.true.)
        name = path(last_slash + 1:)
        if (len(name) < 5) return
        if (name(:3) /= 'lib') return
        library = name(len(name) - 1:) == '.a'
        if (len(name) >= 6) library = library .or. name(len(name) - 5:) == '.dylib'
        marker = index(name, '.so')
        if (marker > 3) then
            if (marker + 2 == len(name)) then
                library = .true.
            else if (name(marker + 3:marker + 3) == '.') then
                suffix = name(marker + 4:)
                library = len(suffix) > 0 .and. &
                    verify(suffix, '0123456789.') == 0
            end if
        end if
    end function configure_library_hint

    subroutine relocate_value(value, project, build, roots, bundles, aliases, relocated)
        character(len=*), intent(in) :: value, project, build, roots(:), bundles(:)
        type(path_alias_t), intent(in) :: aliases(:)
        character(:), allocatable, intent(out) :: relocated
        integer :: i
        relocated = value
        ! Resolve proven aliases before a containing physical root consumes
        ! them (for example a build alias inside a dependency source tree).
        do i = 1, size(aliases)
            call replace_path(relocated, aliases(i)%authored, &
                aliases(i)%replacement, alias=.true.)
        end do
        do i = 1, size(roots)
            call replace_path(relocated, trim(roots(i)), &
                '${CMAKE_CURRENT_LIST_DIR}/../../'//trim(bundles(i)))
        end do
        call replace_path(relocated, trim(build), '${CMAKE_BINARY_DIR}')
        call replace_path(relocated, trim(project), '${CMAKE_CURRENT_LIST_DIR}/..')
    end subroutine relocate_value

    subroutine replace_path(value, old, replacement, alias)
        character(:), allocatable, intent(inout) :: value
        character(len=*), intent(in) :: old, replacement
        logical, intent(in), optional :: alias
        integer :: at, start
        if (len(old) == 0) return
        start = 1
        do
            at = index(value(start:), old)
            if (at == 0) return
            at = at + start - 1
            if (present(alias) .and. at > 1) then
                select case (value(at - 1:at - 1))
                case (';', ' ', '"', "'", '=')
                case default
                    start = at + len(old)
                    cycle
                end select
            end if
            if (at + len(old) <= len(value)) then
                select case (value(at + len(old):at + len(old)))
                case ('/', ';', ' ', '"', "'")
                case default
                    start = at + len(old)
                    cycle
                end select
            end if
            value = value(:at - 1)//replacement//value(at + len(old):)
            start = at + len(replacement)
            if (start > len(value)) return
        end do
    end subroutine replace_path

    function cmake_quote(value, literal) result(escaped)
        character(len=*), intent(in) :: value
        logical, intent(in), optional :: literal
        character(:), allocatable :: escaped
        integer :: i
        logical :: quote_dollar
        quote_dollar = .false.
        if (present(literal)) quote_dollar = literal
        escaped = ''
        do i = 1, len(value)
            if (value(i:i) == '"' .or. iachar(value(i:i)) == 92 .or. &
                (quote_dollar .and. value(i:i) == '$')) &
                escaped = escaped//achar(92)
            escaped = escaped//value(i:i)
        end do
    end function cmake_quote

    function lower(value) result(converted)
        character(len=*), intent(in) :: value
        character(len=len(value)) :: converted
        integer :: i, code
        converted = value
        do i = 1, len(value)
            code = iachar(value(i:i))
            if (code >= iachar('A') .and. code <= iachar('Z')) &
                converted(i:i) = achar(code + 32)
        end do
    end function lower

    function upper(value) result(converted)
        character(len=*), intent(in) :: value
        character(len=len(value)) :: converted
        integer :: i, code
        converted = value
        do i = 1, len(value)
            code = iachar(value(i:i))
            if (code >= iachar('a') .and. code <= iachar('z')) &
                converted(i:i) = achar(code - 32)
        end do
    end function upper

    subroutine compiler_implicit_directories(context, directory_kind, includes, &
            ierr, message)
        !! Only the current native reply can delegate exact compiler SDK roots.
        character(len=*), intent(in) :: directory_kind
        type(cmake_context_t), intent(in) :: context
        type(string_t), allocatable, intent(out) :: includes(:)
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(cmake_context_t) :: current
        type(string_t), allocatable :: grown(:)
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        character(:), allocatable :: text, key, kind, file, toolchains, reply
        character(len=64) :: ancestors(16)
        character(len=PATH_LEN) :: physical
        integer :: depth, pass, status, major, j

        allocate(includes(0))
        ierr = 0
        message = ''
        current = context
        call cmake_context_read_reply(current)
        if (.not. current%request_seen .or. .not. current%has_toolchains) return
        if (.not. allocated(current%reply_index)) return
        reply = current%reply_index(:index(current%reply_index, '/', back=.true.))
        call read_text_file_alloc(current%reply_index, text, status)
        if (status /= 0) return
        toolchains = ''
        major = 0
        do pass = 1, 2
            key = ''
            kind = ''
            file = ''
            depth = 0
            ancestors = ''
            call json_parser_init_strict(parser, text)
            do
                call json_parser_next(parser, event)
                if (event%event_type == JSON_END_OF_INPUT) exit
                if (event%event_type == JSON_ERROR) then
                    ierr = 1
                    message = 'invalid CMake compiler input metadata JSON'
                    return
                end if
                select case (event%event_type)
                case (JSON_KEY)
                    key = event%string_val
                case (JSON_OBJECT_START, JSON_ARRAY_START)
                    depth = depth + 1
                    if (depth > size(ancestors)) then
                        ierr = 1
                        message = 'CMake compiler input metadata exceeds supported nesting'
                        return
                    end if
                    ancestors(depth) = key
                    if (pass == 1 .and. depth == 3) then
                        kind = ''
                        file = ''
                    end if
                    key = ''
                case (JSON_OBJECT_END, JSON_ARRAY_END)
                    if (pass == 1 .and. event%event_type == JSON_OBJECT_END .and. &
                        depth == 3 .and. ancestors(2) == 'objects') then
                        if (kind == 'toolchains') toolchains = file
                    end if
                    depth = depth - 1
                    key = ''
                case (JSON_INTEGER)
                    if (pass == 2 .and. depth == 2) then
                        if (ancestors(2) == 'version' .and. key == 'major') &
                            major = int(event%int_val)
                    end if
                    key = ''
                case (JSON_STRING)
                    if (pass == 2 .and. depth == 1 .and. key == 'kind') &
                        kind = event%string_val
                    if (pass == 1 .and. depth == 3) then
                        if (ancestors(2) == 'objects') then
                            if (key == 'kind') kind = event%string_val
                            if (key == 'jsonFile') file = event%string_val
                        end if
                    else if (pass == 2 .and. depth == 6) then
                        if (ancestors(2) == 'toolchains' .and. &
                            ancestors(4) == 'compiler' .and. &
                            ancestors(5) == 'implicit' .and. &
                            ancestors(6) == directory_kind) then
                            if (.not. fs_path_is_absolute(event%string_val) .or. &
                                len(event%string_val) > PATH_LEN) then
                                ierr = 1
                                message = 'invalid CMake compiler include directory'
                                return
                            end if
                            call canonical_directory(event%string_val, physical)
                            allocate(grown(size(includes) + 1))
                            do j = 1, size(includes)
                                grown(j)%s = includes(j)%s
                            end do
                            grown(size(grown))%s = trim(physical)
                            call move_alloc(grown, includes)
                        end if
                    end if
                    key = ''
                end select
            end do
            if (pass == 2) then
                if (kind /= 'toolchains' .or. major /= 1) then
                    ierr = 1
                    message = 'unsupported CMake compiler input metadata'
                end if
                exit
            end if
            ! File API object names are basenames inside this exact reply.
            if (len(toolchains) == 0) return
            if (index(toolchains, '/') > 0 .or. &
                index(toolchains, achar(92)) > 0) then
                ierr = 1
                message = 'invalid CMake toolchains object path'
                return
            end if
            call read_text_file_alloc(reply//toolchains, text, status)
            if (status /= 0) return
        end do
    end subroutine compiler_implicit_directories

    subroutine mpi_compiler_includes(cache, includes)
        character(len=*), intent(in) :: cache
        type(string_t), allocatable, intent(inout) :: includes(:)
        type(string_t), allocatable :: grown(:)
        character(:), allocatable :: line, key, kind, value, path
        character(len=PATH_LEN) :: physical
        integer :: cursor, first, last, j

        cursor = 1
        do while (next_cache_line(cache, cursor, line))
            call cache_entry(line, key, kind, value)
            select case (key)
            case ('MPI_C_COMPILER_INCLUDE_DIRS', 'MPI_CXX_COMPILER_INCLUDE_DIRS', &
                    'MPI_Fortran_COMPILER_INCLUDE_DIRS')
                ! FindMPI reports native wrapper SDK search roots separately.
            case default
                cycle
            end select
            first = 1
            do while (first <= len(value))
                last = index(value(first:), ';')
                if (last == 0) then
                    last = len(value) + 1
                else
                    last = first + last - 1
                end if
                path = value(first:last - 1)
                first = last + 1
                if (.not. fs_path_is_absolute(path)) cycle
                if (len(path) > PATH_LEN) cycle
                call canonical_directory(path, physical)
                allocate(grown(size(includes) + 1))
                do j = 1, size(includes)
                    grown(j)%s = includes(j)%s
                end do
                grown(size(grown))%s = trim(physical)
                call move_alloc(grown, includes)
            end do
        end do
    end subroutine mpi_compiler_includes

    subroutine validate_cmake_paths(backend, roots, ierr, message, inventory, &
            n_roots, bundles, labels, names, sdk_frameworks)
        type(backend_t), intent(in) :: backend
        character(len=*), allocatable, intent(inout) :: roots(:)
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(input_inventory_t), intent(inout), optional :: inventory
        integer, intent(inout), optional :: n_roots
        character(len=*), allocatable, intent(inout), optional :: bundles(:)
        character(len=*), allocatable, intent(inout), optional :: labels(:), names(:)
        !! Identity lines of the delegated SDK frameworks, one per framework.
        character(:), allocatable, intent(inout), optional :: sdk_frameworks
        character(len=PATH_LEN), allocatable :: files(:)
        type(string_t), allocatable :: implicit_includes(:)
        character(:), allocatable :: sdk_identity
        character(len=PATH_LEN) :: normalized, authored, project, build, physical
        character(len=PATH_LEN) :: cmake_root, toolchain
        character(len=PATH_LEN) :: digest_parts(1)
        character(len=HASH_LEN) :: digest
        character(len=:), allocatable :: text
        character(:), allocatable :: key, path, line, kind, value, module_root
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        integer :: n_files, i, j, depth, count, cursor, provider_root
        character(len=64) :: ancestors(64)
        character(len=PATH_LEN) :: pending_paths(64)
        logical :: generated(64), cmake_input(64), captured, exists, include_path
        logical :: delegated, implicit_include

        allocate(character(len=1048576) :: text)
        ierr = 0
        message = ''
        count = size(roots)
        if (present(n_roots)) count = n_roots
        call canonical_directory(backend%project_dir, project)
        call canonical_directory(cmake_context_build_path(backend%cmake), build)
        call compiler_implicit_directories(backend%cmake, 'includeDirectories', &
            implicit_includes, &
            ierr, message)
        if (ierr /= 0) return
        cmake_root = ''
        toolchain = ''
        call read_text_file(trim(build)//'/CMakeCache.txt', text)
        call mpi_compiler_includes(text, implicit_includes)
        cursor = 1
        do while (next_cache_line(text, cursor, line))
            call cache_entry(line, key, kind, value)
            if (key == 'CMAKE_ROOT' .and. len(value) > 0) &
                call canonical_directory(value, cmake_root)
            if (key == 'CMAKE_TOOLCHAIN_FILE' .and. len(value) > 0) then
                call normalize_path(value, toolchain)
                call canonical_authored_path(toolchain)
            end if
        end do
        call fs_collect_files(trim(build)//'/.cmake/api/v1/reply', '', '.json', &
            '', files, n_files, recursive=.false.)
        if (n_files == 0) then
            ierr = 1
            message = 'CMake input metadata is unavailable'
            return
        end if
        do i = 1, n_files
            if (index(files(i), '/cmakeFiles-') == 0 .and. &
                index(files(i), '/target-') == 0) cycle
            call read_text_file(trim(files(i)), text)
            call json_parser_init_strict(parser, trim(text))
            key = ''
            depth = 0
            ancestors = ''
            pending_paths = ''
            generated = .false.
            cmake_input = .false.
            do
                call json_parser_next(parser, event)
                if (event%event_type == JSON_END_OF_INPUT) exit
                if (event%event_type == JSON_ERROR) then
                    ierr = 1
                    message = 'invalid CMake input metadata JSON'
                    return
                end if
                select case (event%event_type)
                case (JSON_ARRAY_START, JSON_OBJECT_START)
                    depth = depth + 1
                    if (depth > size(ancestors)) then
                        ierr = 1
                        message = 'CMake input metadata exceeds supported nesting'
                        return
                    end if
                    ancestors(depth) = key
                    pending_paths(depth) = ''
                    generated(depth) = .false.
                    cmake_input(depth) = .false.
                    key = ''
                    cycle
                case (JSON_ARRAY_END, JSON_OBJECT_END)
                    if (event%event_type == JSON_OBJECT_END .and. depth > 0) then
                        path = trim(pending_paths(depth))
                        if (len(path) > 0) then
                            if (path(1:1) /= '/') then
                                call normalize_path(trim(project)//'/'//path, normalized)
                            else
                                call normalize_path(path, normalized)
                            end if
                            ! CMake's codemodel also lists outputs and virtual
                            ! .rule entries of targets that have not been built.
                            ! They are not authored inputs to freeze yet.
                            if (index(files(i), '/target-') > 0 .and. &
                                generated(depth) .and. &
                                (inside(normalized, project) .or. &
                                inside(normalized, build))) then
                                inquire(file=trim(normalized), exist=exists)
                                if (.not. exists) then
                                    depth = depth - 1
                                    key = ''
                                    cycle
                                end if
                            end if
                            authored = normalized
                            call canonical_authored_path(normalized)
                            include_path = any(ancestors(:depth) == 'includes') .or. &
                                any(ancestors(:depth) == 'interfaceIncludes')
                            implicit_include = .false.
                            if (include_path) then
                                ! CMake permits absent search directories. The
                                ! project scan detects their later creation.
                                if (input_inventory_cmake_missing_include( &
                                    trim(project), trim(authored))) then
                                    if (present(inventory)) then
                                        call input_inventory_cmake_include_search( &
                                            inventory, trim(authored), ierr, message)
                                        if (ierr /= 0) return
                                    end if
                                    depth = depth - 1
                                    key = ''
                                    cycle
                                end if
                                call canonical_directory(normalized, physical)
                                normalized = physical
                            end if
                            if (include_path .and. present(n_roots) .and. &
                                .not. inside(normalized, build)) then
                                captured = trim(physical) == trim(project)
                                provider_root = 0
                                do j = 1, count
                                    if (.not. inside(physical, roots(j))) cycle
                                    if (index(labels(j), 'cmake-provider:') == 1 .and. &
                                        trim(physical) /= trim(roots(j))) then
                                        ! Providers freeze their include/lib only.
                                        if (.not. inside(physical, trim(roots(j))// &
                                            '/include') .and. .not. inside(physical, &
                                            trim(roots(j))//'/lib')) then
                                            provider_root = j
                                            cycle
                                        end if
                                    end if
                                    captured = .true.
                                end do
                                ! Declared inputs take precedence over the compiler's
                                ! implicit search path, including SYSTEM providers.
                                if (.not. captured .and. provider_root == 0 .and. &
                                    .not. inside(physical, project)) then
                                    do j = 1, size(implicit_includes)
                                        if (trim(physical) == implicit_includes(j)%s) &
                                            implicit_include = .true.
                                    end do
                                end if
                                if (.not. captured .and. .not. implicit_include) then
                                    digest_parts(1) = physical
                                    digest = cache_digest(digest_parts, 1)
                                    call add_source(trim(physical), 'include-'//digest(:16), &
                                        n_roots, roots, bundles, labels, names, &
                                        ierr, message, .false.)
                                    if (ierr /= 0) return
                                    labels(n_roots) = 'cmake-include:'//digest(:16)
                                    if (.not. inside(physical, project) .and. &
                                        provider_root == 0) &
                                        labels(n_roots) = 'cmake-include:sdk-'//digest(:16)
                                    if (provider_root > 0) then
                                        j = len_trim(roots(provider_root)) + 1
                                        bundles(n_roots) = &
                                            trim(bundles(provider_root))//physical(j:)
                                    end if
                                    count = n_roots
                                end if
                            end if
                            captured = inside(normalized, project) .or. &
                                inside(normalized, build)
                            do j = 1, count
                                if (inside(normalized, roots(j))) captured = .true.
                            end do
                            if (include_path .and. .not. captured) then
                                do j = 1, size(implicit_includes)
                                    if (trim(normalized) == implicit_includes(j)%s) &
                                        implicit_include = .true.
                                end do
                            end if
                            ! CMake's installation and exact toolchain stay delegated.
                            ! Authored files under /opt or /usr still need capture.
                            delegated = implicit_include
                            if (index(files(i), '/cmakeFiles-') > 0) then
                                delegated = cmake_input(depth)
                                if (trim(normalized) == trim(toolchain)) &
                                    delegated = .true.
                                ! Some CMake versions omit isCMake on templates.
                                if (len_trim(cmake_root) > 0) then
                                    if (inside(normalized, cmake_root)) &
                                        delegated = .true.
                                end if
                            end if
                            ! An SDK framework is a system library: its SDK
                            ! path and version identify it, not its bytes.
                            if (.not. captured .and. .not. delegated .and. &
                                any(ancestors(:depth) == 'frameworks')) then
                                call sdk_framework_identity(trim(normalized), &
                                    sdk_identity, delegated)
                                if (delegated .and. present(sdk_frameworks)) then
                                    if (index(sdk_frameworks, sdk_identity) == 0) &
                                        sdk_frameworks = sdk_frameworks//sdk_identity
                                end if
                            end if
                            if (delegated) captured = .true.
                            ! Configure inputs declare authored module roots,
                            ! independently of target header/source directories.
                            if (.not. captured .and. present(n_roots) .and. &
                                index(files(i), '/cmakeFiles-') > 0 .and. &
                                .not. generated(depth)) then
                                module_root = normalized(:index(trim(normalized), &
                                    '/', back=.true.) - 1)
                                inquire(file=trim(normalized), exist=exists)
                                if (exists .and. .not. inside(project, module_root)) then
                                    digest_parts(1) = module_root
                                    digest = cache_digest(digest_parts, 1)
                                    call add_source(module_root, 'module-'//digest(:16), &
                                        n_roots, roots, bundles, labels, names, &
                                        ierr, message, .false.)
                                    if (ierr /= 0) return
                                    labels(n_roots) = 'cmake-module:'//digest(:16)
                                    count = n_roots
                                    captured = .true.
                                end if
                            end if
                            if (.not. captured) then
                                ierr = 1
                                ! Name the path as CMake reported it; a symlinked
                                ! prefix (Homebrew's share/cmake) hides it otherwise.
                                message = 'unsupported uncaptured external CMake input: '// &
                                    trim(authored)
                                if (trim(authored) /= trim(normalized)) message = &
                                    trim(message)//' (resolved '//trim(normalized)//')'
                                return
                            end if
                            if (present(inventory)) then
                                if (.not. inside(normalized, build) .and. &
                                    .not. delegated) then
                                    call input_inventory_cmake_reference( &
                                        inventory, trim(authored), ierr, message)
                                    if (ierr /= 0) return
                                    if (.not. inventory_has_path(inventory, normalized)) then
                                        ierr = 1
                                        message = 'referenced CMake input is missing or unsupported: '// &
                                            trim(normalized)
                                        return
                                    end if
                                end if
                            end if
                        end if
                    end if
                    if (depth > 0) depth = depth - 1
                    key = ''
                    cycle
                case (JSON_KEY)
                    key = event%string_val
                    cycle
                case (JSON_BOOL)
                    if (key == 'isGenerated' .and. depth > 0) &
                        generated(depth) = event%bool_val
                    if (key == 'isCMake' .and. depth > 0 .and. &
                        index(files(i), '/cmakeFiles-') > 0) &
                        cmake_input(depth) = event%bool_val
                    key = ''
                    cycle
                end select
                if (event%event_type /= JSON_STRING) cycle
                ! Target artifacts are outputs relative to the build tree.
                if (any(ancestors(:depth) == 'artifacts')) cycle
                ! Target install destinations/prefix are output locations.
                if (any(ancestors(:depth) == 'install') .and. &
                    (any(ancestors(:depth) == 'destinations') .or. &
                    any(ancestors(:depth) == 'prefix'))) cycle
                if (key /= 'path') cycle
                path = event%string_val
                if (len(path) == 0) cycle
                pending_paths(depth) = path
                key = ''
            end do
        end do
    end subroutine validate_cmake_paths

    logical function inventory_has_path(inventory, path) result(found)
        type(input_inventory_t), intent(in) :: inventory
        character(len=*), intent(in) :: path
        integer :: i, j
        character(len=:), allocatable :: relative
        character(len=PATH_LEN) :: root
        found = .false.
        do i = 1, inventory%root_count
            call canonical_directory(inventory%roots(i)%physical_path, root)
            if (.not. inside(path, root)) cycle
            if (trim(path) == trim(root)) then
                found = .true.
                return
            end if
            relative = path(len_trim(root) + 2:)
            do j = 1, inventory%entry_count
                if (inventory%entries(j)%root_alias /= &
                    inventory%roots(i)%canonical_alias) cycle
                if (trim(inventory%entries(j)%relative_path) /= relative) cycle
                found = .true.
                return
            end do
        end do
    end function inventory_has_path

    subroutine sdk_framework_identity(path, identity, sdk)
        !! <sdk>/System/Library/Frameworks/<name>.framework of an SDK whose
        !! SDKSettings.json names its version, as "<framework> <sdk> <version>".
        character(len=*), intent(in) :: path
        character(:), allocatable, intent(out) :: identity
        logical, intent(out) :: sdk
        character(len=*), parameter :: frameworks = '/System/Library/Frameworks/'
        character(len=PATH_LEN) :: physical
        character(:), allocatable :: root, name, text, key, version
        type(json_parser_t) :: parser
        type(json_event_t) :: event
        integer :: at, status, depth
        logical :: resolved

        sdk = .false.
        identity = ''
        call fs_realpath(path, physical, resolved)
        if (.not. resolved) return
        at = index(trim(physical), frameworks, back=.true.)
        if (at <= 5) return
        root = physical(:at - 1)
        name = trim(physical(at + len(frameworks):))
        if (root(len(root) - 3:) /= '.sdk') return
        if (len(name) <= 10 .or. index(name, '/') > 0) return
        if (name(len(name) - 9:) /= '.framework') return
        call read_text_file_alloc(root//'/SDKSettings.json', text, status)
        if (status /= 0) return
        call json_parser_init_strict(parser, text)
        key = ''
        version = ''
        depth = 0
        do
            call json_parser_next(parser, event)
            select case (event%event_type)
            case (JSON_END_OF_INPUT, JSON_ERROR)
                exit
            case (JSON_OBJECT_START, JSON_ARRAY_START)
                depth = depth + 1
            case (JSON_OBJECT_END, JSON_ARRAY_END)
                depth = depth - 1
            case (JSON_KEY)
                key = event%string_val
                cycle
            case (JSON_STRING)
                if (depth == 1 .and. key == 'Version') version = event%string_val
            end select
            key = ''
        end do
        if (event%event_type == JSON_ERROR .or. len(version) == 0) return
        if (index(version, new_line('a')) > 0) return
        identity = trim(physical)//' '//root//' '//version//new_line('a')
        sdk = .true.
    end subroutine sdk_framework_identity

    subroutine canonical_authored_path(path)
        character(len=*), intent(inout) :: path
        character(len=PATH_LEN) :: parent
        character(len=:), allocatable :: leaf
        integer :: separator
        logical :: ok

        ! Resolve directory aliases while retaining the authored leaf: the
        ! inventory must still reject a referenced unsafe file symlink.
        separator = index(trim(path), '/', back=.true.)
        if (separator <= 1) return
        leaf = trim(path(separator + 1:))
        call fs_realpath(path(:separator - 1), parent, ok)
        if (ok) path = trim(parent)//'/'//leaf
    end subroutine canonical_authored_path

    subroutine canonical_directory(path, normalized)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: normalized
        logical :: ok

        call fs_realpath(path, normalized, ok)
        if (.not. ok) call normalize_path(path, normalized)
    end subroutine canonical_directory

    subroutine generation_build_directory(build_root, project, build, recorded, &
            ierr, message)
        !! The project-relative build directory of a frozen generation view.
        !! Its cache script names the build tree only as ${CMAKE_BINARY_DIR},
        !! so an absolute caller tree maps to a view-local directory; the view
        !! must never configure into the caller's tree.
        character(len=*), intent(in) :: build_root, project, build
        character(:), allocatable, intent(out) :: recorded
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        ierr = 0
        message = ''
        recorded = trim(build_root)
        if (.not. fs_path_is_absolute(recorded)) return
        if (build == project) then
            ierr = 1
            message = 'resident CMake requires an out-of-source build directory'
        else if (inside(build, project)) then
            recorded = build(len(project) + 2:)
        else
            recorded = CMAKE_EXTERNAL_BUILD_DIR
        end if
    end subroutine generation_build_directory

    logical function inside(path, root) result(matches)
        character(len=*), intent(in) :: path, root
        integer :: n
        n = len_trim(root)
        matches = trim(path) == trim(root)
        if (len_trim(path) <= n) return
        if (path(:n) /= trim(root)) return
        matches = path(n + 1:n + 1) == '/'
    end function inside

    subroutine cmake_registered_names(backend, names, count, ierr, message)
        type(backend_t), intent(in) :: backend
        character(len=*), allocatable, intent(out) :: names(:)
        integer, intent(out) :: count, ierr
        character(len=*), intent(out) :: message
        type(project_model_t) :: model
        character(len=:), allocatable :: detail
        type(cm_plan_t) :: native_plan
        integer :: n_args, i

        call reserve(names, 0)
        count = 0
        message = ''
        if (native_cmake_selected(backend%project_dir)) then
            call native_cmake_configure(backend%cmake, native_plan)
            ierr = 1
            message = native_plan%error
            if (len_trim(message) > 0) return
            call reserve(names, size(native_plan%tests))
            do n_args = 1, size(native_plan%tests)
                if (len(native_plan%tests(n_args)%name) > len(names)) then
                    message = 'native registered test name exceeds capacity'
                    return
                end if
                count = count + 1
                names(count) = native_plan%tests(n_args)%name
            end do
            ierr = 0
            return
        end if
        call model_init(model, 'cmake', '')
        call cmake_model_load_cases(backend%cmake, model, ierr, detail)
        if (ierr /= 0) then
            message = detail
            return
        end if
        call reserve(names, model%n_cases)
        do i = 1, model%n_cases
            ! Cases a test preset filters out are not part of the inventory.
            if (model%cases(i)%default_excluded) cycle
            if (len(model%cases(i)%name) > len(names)) then
                ierr = 1
                message = 'registered CTest name exceeds supported length'
                return
            end if
            count = count + 1
            names(count) = model%cases(i)%name
        end do
        ierr = 0
    end subroutine cmake_registered_names
end module fo_cmake_generation
