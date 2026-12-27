module fo_lint
    use, intrinsic :: iso_fortran_env, only: error_unit, int64
    use fo_util, only: json_int, make_tmpfile, delete_tmpfile, &
        clean_root_build_artifacts
    use fo_fs, only: fs_make_dir, fs_remove_tree, fs_collect_files, &
        fs_collect_mod_dirs, fs_collect_git_checkouts
    use fo_process, only: process_run_argv_logged, argv_push, argv_push_split
    use fo_lint_shortcircuit, only: shortcircuit_scan_file
    use fo_lint_testfail, only: testfail_scan_file
    use fo_fpm_config, only: fpm_config_t, fpm_config_init, fpm_config_parse
    use fo_compiler_flags, only: ARRAY_TEMPORARY_WARNING_FLAG
    use fortstd_json_build, only: json_escape_string
    use fortstd_map, only: str_map_t
    use fortstd_string, only: string_list_t, to_lower
    use fortstd_system, only: file_exists
    use fo_lint_lex, only: is_ident_char
    use fo_lint_key, only: warning_keys
    use fo_cache, only: cache_t, cache_init, cache_store_binary, cache_restore_binary, &
        HASH_LEN
    use fo_source_files, only: source_files
    use fo_reserve, only: reserve, grown_size
    implicit none
    private
    public :: lint_warning_t, lint_compiler, lint_all_json
    public :: lint_testfail_files
    public :: lint_dedup_warnings
    public :: collect_dependency_sources, project_sources
    public :: skip_generated_source

    type :: lint_warning_t
        character(len=256) :: file = ''
        integer :: line = 0
        integer :: column = 0
        character(len=512) :: message = ''
    end type lint_warning_t

    interface reserve
        module procedure reserve_warnings
    end interface reserve

contains

    subroutine reserve_warnings(list, needed)
        type(lint_warning_t), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        type(lint_warning_t), allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(list)) n = size(list)
        if (allocated(list) .and. n >= needed) return
        allocate (grown(grown_size(n, needed)))
        if (n > 0) grown(1:n) = list
        call move_alloc(grown, list)
    end subroutine reserve_warnings

    subroutine add_warning(warnings, n_warnings, file, line, column, message)
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings
        character(len=*), intent(in) :: file, message
        integer, intent(in) :: line, column

        n_warnings = n_warnings + 1
        call reserve(warnings, n_warnings)
        warnings(n_warnings) = lint_warning_t(file, line, column, message)
    end subroutine add_warning

    subroutine project_sources(dir, files, n_files)
        character(len=*), intent(in) :: dir
        character(len=512), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n_files
        type(string_list_t) :: found
        integer :: i, status

        call source_files(trim(dir), found, status)
        n_files = found%n
        allocate (files(n_files))
        do i = 1, n_files
            files(i) = found%items(i)%s
        end do
    end subroutine project_sources

    subroutine collect_dependency_sources(dir, files, n_files)
        !! Sources of the dependencies fetched into build/dependencies (fpm)
        !! and build/_deps/NAME-src (CMake FetchContent), without their own
        !! build trees.
        character(len=*), intent(in) :: dir
        character(len=512), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n_files
        character(len=512), allocatable :: roots(:), hits(:)
        character(len=*), parameter :: bases(2) = ['build/dependencies', &
            'build/_deps       ']
        integer :: b, k, i, n_roots, n_hits, at
        logical :: ok

        call reserve(files, 0)
        n_files = 0
        do b = 1, size(bases)
            call fs_collect_git_checkouts(trim(dir)//'/'//trim(bases(b)), roots, &
                n_roots, ok)
            if (.not. ok) cycle
            do k = 1, n_roots
                if (b == 2) then
                    at = len_trim(roots(k))
                    if (at < 4) cycle
                    if (roots(k)(at - 3:at) /= '-src') cycle
                end if
                call project_sources(library_folder(trim(roots(k))), hits, n_hits)
                call reserve(files, n_files + n_hits)
                do i = 1, n_hits
                    n_files = n_files + 1
                    files(n_files) = hits(i)
                end do
            end do
        end do
    end subroutine collect_dependency_sources

    function library_folder(root) result(folder)
        !! Tests and examples of a dependency can have modules with the names of
        !! others. Without a manifest nobody knows which folder is the library.
        character(len=*), intent(in) :: root
        character(len=:), allocatable :: folder
        type(fpm_config_t) :: config
        integer :: status

        folder = root
        if (.not. file_exists(root//'/fpm.toml')) return
        call fpm_config_init(config)
        call fpm_config_parse(root, config, status)
        if (status == 0) folder = root//'/'//trim(config%source_dir)
    end function library_folder

    logical function skip_generated_source(root, path, nested_build_dirs)
        !! True for a path under a generated, vendored or hidden directory.
        !! nested_build_dirs also skips build and CMakeFiles below the top level.
        character(len=*), intent(in) :: root, path
        logical, intent(in) :: nested_build_dirs

        character(len=512) :: rel, first, padded
        integer :: root_len, slash

        rel = trim(path)
        root_len = len_trim(root)
        if (root_len > 0 .and. len_trim(path) > root_len) then
            if (path(1:root_len) == root(1:root_len)) then
                rel = path(root_len + 1:)
                if (rel(1:1) == '/') rel = rel(2:)
            end if
        end if

        first = rel
        slash = index(first, '/')
        if (slash > 0) first = first(1:slash - 1)

        skip_generated_source = .true.
        if (index(trim(first), 'build') == 1) return
        if (trim(first) == 'SRC') return
        if (len_trim(first) > 0) then
            if (first(1:1) == '.') return
        end if

        padded = '/'//trim(rel)//'/'
        if (nested_build_dirs .and. index(padded, '/build/') > 0) return
        if (index(padded, '/_skbuild/') > 0) return
        if (nested_build_dirs .and. index(padded, '/CMakeFiles/') > 0) return
        if (index(padded, '/_deps/') > 0) return
        if (index(padded, '/dependencies/') > 0) return
        if (index(padded, '/deps-src/') > 0) return
        if (index(padded, '/.git/') > 0) return
        if (index(padded, '/.venv/') > 0) return
        if (index(padded, '/venv/') > 0) return
        if (index(padded, '/site-packages/') > 0) return
        if (index(padded, '/node_modules/') > 0) return

        skip_generated_source = .false.
    end function skip_generated_source

    subroutine lint_compiler(dir, warnings, n_warnings, selected)
        character(len=*), intent(in) :: dir
        type(lint_warning_t), allocatable, intent(out) :: warnings(:)
        integer, intent(out) :: n_warnings
        character(len=*), intent(in), optional :: selected(:)

        character(len=512) :: moddir
        character(len=512), allocatable :: files(:), folders(:)
        character(len=:), allocatable :: mod_flags, search_flags, options
        character(len=256) :: test_dir
        character(len=HASH_LEN), allocatable :: keys(:)
        type(cache_t) :: cache
        integer :: n_files, i, n_removed, k, local_n, status
        type(lint_warning_t), allocatable :: local_w(:)

        n_warnings = 0
        call reserve(warnings, 0)
        call find_mod_include_flags(dir, mod_flags, folders)
        call project_test_dir(dir, test_dir)

        ! Defence in depth: clear any stray root .mod/.smod/.o before linting, the
        ! same sweep the build does, so lint leaves the project root clean.
        call clean_root_build_artifacts(dir, n_removed)

        ! Direct gfortran's module output to a temp dir. Without -J, even
        ! -fsyntax-only writes .mod into the cwd (the project root), where they
        ! shadow build/fo/mod and break later builds with stale module interfaces.
        call make_tmpfile('fo_lint_mod', moddir)
        call fs_make_dir(trim(moddir))
        search_flags = mod_flags
        mod_flags = mod_flags//' -J'//trim(moddir)

        if (present(selected)) then
            n_files = size(selected)
            allocate (files(n_files))
            files = selected
        else
            call project_sources(dir, files, n_files)
        end if

        ! A key is empty where the store cannot be used.
        call lint_options(options)
        call warning_keys(files(:n_files), options//search_flags, &
            folders, keys)
        call cache_init(cache, status)
        if (status /= 0) keys = ''

        ! Each file's -fsyntax-only pass is independent (dependency interfaces come
        ! from the build's -I dirs, not the throwaway -J output), so compile them in
        ! parallel: a per-thread buffer collects findings, merged under a critical
        ! section. process_run and make_tmpfile are async-signal-safe and OpenMP-safe,
        ! the same primitives the build's parallel compile uses.
        !$omp parallel default(shared) private(i, k, local_w, local_n)
        !$omp do schedule(dynamic)
        do i = 1, n_files
            if (len_trim(files(i)) /= 0) then
                local_n = 0
                call lint_file_compiler(trim(files(i)), options, mod_flags, cache, &
                    keys(i), local_w, local_n)
                call lint_file_lengths(trim(files(i)), local_w, local_n)
                call lint_file_shortcircuit(trim(files(i)), local_w, local_n)
                if (is_test_source(dir, files(i), test_dir)) &
                    call lint_file_testfail(trim(files(i)), local_w, local_n)
                !$omp critical (lint_merge)
                call reserve(warnings, n_warnings + local_n)
                do k = 1, local_n
                    n_warnings = n_warnings + 1
                    warnings(n_warnings) = local_w(k)
                end do
                !$omp end critical (lint_merge)
            end if
        end do
        !$omp end do
        !$omp end parallel

        call sort_warnings(warnings, n_warnings)
        call fs_remove_tree(trim(moddir))
    end subroutine lint_compiler

    subroutine find_mod_include_flags(dir, flags, moddirs)
        character(len=*), intent(in) :: dir
        character(len=:), allocatable, intent(out) :: flags
        character(len=512), allocatable, intent(out) :: moddirs(:)
        integer :: n_moddirs, i

        flags = ''
        call fs_collect_mod_dirs(trim(dir)//'/build', moddirs, n_moddirs)
        moddirs = pack(moddirs(:n_moddirs), len_trim(moddirs(:n_moddirs)) > 0)
        do i = 1, size(moddirs)
            flags = flags//' -I'//trim(moddirs(i))
        end do
    end subroutine find_mod_include_flags

    subroutine lint_file_lengths(filepath, warnings, n_warnings)
        character(len=*), intent(in) :: filepath
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        character(len=2048) :: line
        character(len=64) :: message
        integer :: u, iostat, lineno, linelen

        open (newunit=u, file=trim(filepath), status='old', iostat=iostat)
        if (iostat /= 0) return

        lineno = 0
        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            lineno = lineno + 1
            linelen = len_trim(line)
            if (linelen > 132) then
                block
                    character(len=len(line)) :: stripped
                    stripped = adjustl(line)
                    if (stripped(1:1) == '#') cycle
                end block
                write (message, '(a,i0,a)') 'line exceeds 132 characters (', linelen, &
                    ' chars)'
                call add_warning(warnings, n_warnings, filepath, lineno, 133, message)
            end if
        end do
        close (u)
    end subroutine lint_file_lengths

    subroutine lint_options(options)
        character(len=:), allocatable, intent(out) :: options

        options = ' -fsyntax-only'
        ! Preprocess like the real build: source files carry #ifdef guards
        ! (optional features), which a non-preprocessed pass misreads as illegal
        ! directives.
        options = options//' -cpp'
        options = options//' -Wall'
        options = options//' -Wextra'
        options = options//' '//ARRAY_TEMPORARY_WARNING_FLAG
        options = options//' -Wno-unused'
        ! -Wcompare-reals (from -Wextra) fires on deliberate exact float idioms
        ! that have no safe rewrite: NaN tests (x /= x), exact-zero guards
        ! (x == 0.0), endpoint/step matches (t == tout, t + h /= t), and
        ! serial-vs-parallel determinism checks. It carries no signal here.
        options = options//' -Wno-compare-reals'
        options = options//' -Wimplicit-interface'
        options = options//' -Wimplicit-procedure'
    end subroutine lint_options

    subroutine lint_file_compiler(filepath, options, mod_flags, cache, key, warnings, &
            n_warnings)
        character(len=*), intent(in) :: filepath, options, mod_flags
        type(cache_t), intent(in) :: cache
        character(len=*), intent(in) :: key
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        character(len=512) :: errfile
        character(len=1024) :: line
        character(len=256) :: cur_file
        integer :: cur_line, cur_col
        integer :: u, iostat
        character(len=:), allocatable :: packed
        integer :: n_args, exitcode, status
        logical :: is_known

        call make_tmpfile('fo_lint_gfortran', errfile)
        is_known = .false.
        if (len_trim(key) > 0) call cache_restore_binary(cache, key, trim(errfile), is_known)
        if (.not. is_known) call run_compiler()

        cur_file = ''
        cur_line = 0
        cur_col = 0

        open (newunit=u, file=errfile, status='old', iostat=iostat)
        if (iostat == 0) then
            do
                read (u, '(a)', iostat=iostat) line
                if (iostat /= 0) exit
                call parse_gfortran_warning(line, cur_file, cur_line, &
                    cur_col, warnings, n_warnings)
            end do
            close (u)
        end if
        call delete_tmpfile(errfile)

    contains

        subroutine run_compiler()
            n_args = 0
            call argv_push(packed, n_args, 'gfortran')
            call argv_push_split(packed, n_args, options)
            call argv_push_split(packed, n_args, trim(mod_flags))
            call argv_push(packed, n_args, trim(filepath))
            call process_run_argv_logged('', packed, n_args, trim(errfile), &
                .false., 120, exitcode)
            ! 1: the file has an error. Anything else is a failed run.
            if (len_trim(key) > 0 .and. (exitcode == 0 .or. exitcode == 1)) &
                call cache_store_binary(cache, key, trim(errfile), status)
        end subroutine run_compiler
    end subroutine lint_file_compiler

    subroutine sort_warnings(warnings, n_warnings)
        !! Stable order by (file, line, column) so parallel collection still yields
        !! deterministic output. Insertion sort: warnings are few.
        type(lint_warning_t), intent(inout) :: warnings(:)
        integer, intent(in) :: n_warnings

        type(lint_warning_t) :: key
        integer :: i, j

        do i = 2, n_warnings
            key = warnings(i)
            j = i - 1
            do while (j >= 1)
                if (.not. warning_after(warnings(j), key)) exit
                warnings(j + 1) = warnings(j)
                j = j - 1
            end do
            warnings(j + 1) = key
        end do
    end subroutine sort_warnings

    logical function warning_after(a, b)
        !! True if a sorts after b by file, then line, then column.
        type(lint_warning_t), intent(in) :: a, b

        warning_after = .false.
        if (trim(a%file) /= trim(b%file)) then
            warning_after = trim(a%file) > trim(b%file)
        else if (a%line /= b%line) then
            warning_after = a%line > b%line
        else
            warning_after = a%column > b%column
        end if
    end function warning_after

    subroutine lint_file_shortcircuit(filepath, warnings, n_warnings)
        !! Append short-circuit-evaluation hazards found by the textual detector.
        character(len=*), intent(in) :: filepath
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        integer, allocatable :: hit_line(:)
        integer :: n_hits, k
        character(len=512), allocatable :: hit_msg(:)

        n_hits = 0
        call shortcircuit_scan_file(filepath, hit_line, hit_msg, n_hits)
        do k = 1, n_hits
            call add_warning(warnings, n_warnings, filepath, hit_line(k), 0, hit_msg(k))
        end do
    end subroutine lint_file_shortcircuit

    subroutine lint_file_testfail(filepath, warnings, n_warnings)
        !! Append the finding for a test program with no failure path.
        character(len=*), intent(in) :: filepath
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        integer :: hit_line(1), n_hits
        character(len=512) :: hit_msg(1)

        n_hits = 0
        call testfail_scan_file(filepath, hit_line, hit_msg, n_hits, 1)
        if (n_hits > 0) call add_warning(warnings, n_warnings, filepath, &
            hit_line(1), 0, hit_msg(1))
    end subroutine lint_file_testfail

    subroutine lint_testfail_files(dir, selected, n_selected, warnings, n_warnings)
        !! Scan a caller-supplied file list for test programs that cannot fail.
        !!
        !! This is text-only: no compile, no -fsyntax-only pass, no build
        !! artifacts. It exists separately from lint_compiler so the staged
        !! pipeline can run the rule on every invocation without paying for the
        !! per-file compile that lint_compiler does. A cheap-tier rule that can
        !! only be reached through the expensive path is a rule that never runs.
        character(len=*), intent(in) :: dir
        character(len=*), intent(in) :: selected(:)
        integer, intent(in) :: n_selected
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(out) :: n_warnings

        character(len=64) :: test_dir
        integer :: i, j
        logical :: already

        n_warnings = 0
        call reserve(warnings, 0)
        call project_test_dir(dir, test_dir)
        do i = 1, n_selected
            if (len_trim(selected(i)) == 0) cycle
            if (.not. is_test_source(dir, selected(i), test_dir)) cycle

            ! The caller's list can name the same path more than once: the
            ! staged pipeline unions `git diff`, `git diff --cached` and the
            ! untracked set, and a file can appear in two of those at once.
            ! Reporting it twice would inflate the count in the failure line.
            already = .false.
            do j = 1, i - 1
                if (trim(selected(j)) == trim(selected(i))) then
                    already = .true.
                    exit
                end if
            end do
            if (already) cycle

            call lint_file_testfail(trim(selected(i)), warnings, n_warnings)
        end do
    end subroutine lint_testfail_files

    subroutine project_test_dir(dir, test_dir)
        !! Name of the project's test source directory, from fpm.toml when the
        !! project has one, else fpm's default.
        character(len=*), intent(in) :: dir
        character(len=*), intent(out) :: test_dir

        type(fpm_config_t) :: config
        integer :: ierr
        logical :: has_manifest

        test_dir = 'test'
        inquire (file=trim(dir)//'/fpm.toml', exist=has_manifest)
        if (.not. has_manifest) return
        call fpm_config_init(config)
        call fpm_config_parse(dir, config, ierr)
        if (ierr == 0 .and. len_trim(config%test_dir) > 0) &
            test_dir = trim(config%test_dir)
    end subroutine project_test_dir

    logical function is_test_source(root, path, test_dir)
        !! True when path sits under the project's test directory. Only test
        !! programs are held to the failure-path rule: a program under src/ or
        !! app/ is a tool, not a check, and may exit 0 always. 'tests' is
        !! accepted alongside the configured name for CMake-style layouts.
        character(len=*), intent(in) :: root, path, test_dir

        character(len=512) :: rel, first
        integer :: root_len, slash

        rel = trim(path)
        root_len = len_trim(root)
        if (root_len > 0 .and. len_trim(path) > root_len) then
            if (path(1:root_len) == root(1:root_len)) then
                rel = path(root_len + 1:)
                if (rel(1:1) == '/') rel = rel(2:)
            end if
        end if

        first = rel
        slash = index(first, '/')
        if (slash > 0) first = first(1:slash - 1)

        is_test_source = trim(first) == trim(test_dir) .or. trim(first) == 'tests'
    end function is_test_source

    subroutine parse_gfortran_warning(line, cur_file, cur_line, cur_col, &
            warnings, n_warnings)
        character(len=*), intent(in) :: line
        character(len=256), intent(inout) :: cur_file
        integer, intent(inout) :: cur_line, cur_col
        type(lint_warning_t), allocatable, intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        character(len=1024) :: clean
        integer :: ext_pos, c1, c2, c3, iostat
        character(len=32) :: num_str

        clean = adjustl(line)
        if (len_trim(clean) == 0) return

        ext_pos = index(clean, '.f90:')
        if (ext_pos == 0) ext_pos = index(clean, '.F90:')
        if (ext_pos > 0) then
            c1 = ext_pos + 4
            c2 = index(clean(c1 + 1:), ':')
            if (c2 > 0) then
                c2 = c1 + c2
                num_str = clean(c1 + 1:c2 - 1)
                read (num_str, *, iostat=iostat) cur_line
                if (iostat == 0) then
                    cur_file = clean(1:c1 - 1)
                    cur_col = 0
                    c3 = index(clean(c2 + 1:), ':')
                    if (c3 > 0) then
                        c3 = c2 + c3
                        num_str = clean(c2 + 1:c3 - 1)
                        read (num_str, *, iostat=iostat) cur_col
                        if (iostat /= 0) cur_col = 0
                    end if
                end if
            end if
            return
        end if

        if (index(clean, 'Warning:') /= 1) return
        if (index(clean, "Can't open module file") > 0) return
        if (index(clean, 'Fatal Error') > 0) return
        if (index(clean, 'stack-var-size') > 0) return
        if (len_trim(cur_file) == 0) return
        call add_warning(warnings, n_warnings, cur_file, cur_line, cur_col, clean)
    end subroutine parse_gfortran_warning

    function lint_all_json(imports, n_imports, warnings, n_warnings, &
            deep_json, deep_count, deep_error) &
            result(json)
        character(len=*), intent(in) :: imports     !! a JSON array
        integer, intent(in) :: n_imports
        type(lint_warning_t), intent(in) :: warnings(*)
        integer, intent(in) :: n_warnings
        character(len=*), intent(in), optional :: deep_json, deep_error
        integer, intent(in), optional :: deep_count
        character(len=:), allocatable :: json

        integer :: i, total, n_emitted

        total = n_imports + n_warnings
        if (present(deep_count)) total = total + deep_count
        json = '{"unused_imports":'//imports//',"warnings":['

        n_emitted = 0
        do i = 1, n_warnings
            if (n_emitted > 0) json = trim(json)//','
            n_emitted = n_emitted + 1
            json = trim(json)//'{"file":"'// &
                trim(json_escape_string(warnings(i)%file))//'"'// &
                ',"line":'//trim(json_int(warnings(i)%line))// &
                ',"column":'//trim(json_int(warnings(i)%column))// &
                ',"message":"'// &
                trim(json_escape_string(warnings(i)%message))//'"}'
        end do

        json = trim(json)//'],"count":'//trim(json_int(total))
        if (present(deep_json)) json = json//',"deep_diagnostics":'//deep_json
        if (present(deep_error)) then
            if (len(deep_error) > 0) json = json//',"deep_error":"'// &
                json_escape_string(deep_error)//'"'
        end if
        json = json//'}'
    end function lint_all_json

    pure subroutine strip_leading(str)
        character(len=*), intent(inout) :: str
        integer :: i

        do i = 1, len_trim(str)
            if (str(i:i) /= ' ' .and. str(i:i) /= char(9)) then
                str = str(i:)
                return
            end if
        end do
        str = ''
    end subroutine strip_leading

    pure subroutine strip_trailing(str)
        character(len=*), intent(inout) :: str
        integer :: i

        do i = len_trim(str), 1, -1
            if (str(i:i) /= ' ' .and. str(i:i) /= char(9)) then
                str(i + 1:) = ''
                return
            end if
        end do
        str = ''
    end subroutine strip_trailing

    pure logical function starts_with(str, prefix)
        character(len=*), intent(in) :: str, prefix

        starts_with = .false.
        if (len_trim(str) >= len(prefix)) starts_with = (str(1:len(prefix)) == prefix)
    end function starts_with

    pure logical function is_symbol_boundary_before(line, pos)
        character(len=*), intent(in) :: line
        integer, intent(in) :: pos

        character(len=1) :: before_ch, kind_prefix

        is_symbol_boundary_before = .true.
        if (pos <= 1) return

        before_ch = line(pos - 1:pos - 1)
        if (.not. is_ident_char(before_ch)) return

        is_symbol_boundary_before = .false.
        if (before_ch /= '_' .or. pos <= 2) return

        kind_prefix = line(pos - 2:pos - 2)
        is_symbol_boundary_before = (kind_prefix >= '0' .and. kind_prefix <= '9') .or. &
            kind_prefix == '"' .or. kind_prefix == "'"
    end function is_symbol_boundary_before

    subroutine lint_dedup_warnings(warnings, n_warnings)
        type(lint_warning_t), intent(inout) :: warnings(:)
        integer, intent(inout) :: n_warnings

        type(str_map_t) :: known
        character(len=:), allocatable :: key
        integer :: i, out

        out = 0
        do i = 1, n_warnings
            key = trim(warnings(i)%file)//':'//json_int(warnings(i)%line)//':'// &
                trim(warnings(i)%message)
            if (known%has(key)) cycle
            call known%set(key, int(i, int64))
            out = out + 1
            if (out /= i) warnings(out) = warnings(i)
        end do
        n_warnings = out
    end subroutine lint_dedup_warnings

end module fo_lint
