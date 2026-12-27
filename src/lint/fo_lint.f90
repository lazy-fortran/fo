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
    use fortstd_string, only: to_lower
    use fo_lint_lex, only: is_ident_char
    use fo_lint_key, only: warning_keys
    use fo_cache, only: cache_t, cache_init, cache_store_binary, cache_restore_binary, &
        HASH_LEN
    use fo_reserve, only: reserve, grown_size
    implicit none
    private
    public :: lint_finding_t, lint_file, lint_files, lint_dir
    public :: lint_warning_t, lint_compiler, lint_all_json
    public :: lint_testfail_files
    public :: lint_dedup_warnings
    public :: lint_fix_dir
    public :: collect_fortran_sources, collect_dependency_sources
    public :: skip_generated_source

    ! A use line holds at most 1024 characters, so 512 symbols never overflow.
    integer, parameter :: MAX_SYMS = 512
    integer, parameter :: MAX_SYM_LEN = 128
    ! Initial usage-scan buffer; it grows, because a module plus all of its
    ! submodule bodies can exceed any fixed size and a truncated scan reports
    ! used imports as unused.
    integer, parameter :: INITIAL_LINT_LINES = 4000

    type :: lint_finding_t
        character(len=256) :: file = ''
        integer :: line = 0
        character(len=128) :: module_name = ''
        character(len=128) :: symbol = ''
    end type lint_finding_t

    type :: lint_warning_t
        character(len=256) :: file = ''
        integer :: line = 0
        integer :: column = 0
        character(len=512) :: message = ''
    end type lint_warning_t

    interface reserve
        module procedure reserve_findings, reserve_warnings
    end interface reserve

contains

    subroutine reserve_findings(list, needed)
        type(lint_finding_t), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        type(lint_finding_t), allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(list)) n = size(list)
        if (allocated(list) .and. n >= needed) return
        allocate (grown(grown_size(n, needed)))
        if (n > 0) grown(1:n) = list
        call move_alloc(grown, list)
    end subroutine reserve_findings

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

    subroutine lint_file(filename, findings, n_findings)
        character(len=*), intent(in) :: filename
        type(lint_finding_t), allocatable, intent(inout) :: findings(:)
        integer, intent(inout) :: n_findings

        character(len=512) :: no_extra(1)

        no_extra(1) = ''
        call lint_file_ex(filename, no_extra, 0, findings, n_findings)
    end subroutine lint_file

    subroutine lint_file_ex(filename, extra_files, n_extra, findings, n_findings)
        !! Report unused imports in filename. extra_files are sibling sources
        !! (the module's submodules, or vice versa) whose bodies are appended to
        !! the usage scan only: a submodule inherits its parent module's
        !! imports, so an import used solely in a submodule is not unused.
        character(len=*), intent(in) :: filename
        character(len=*), intent(in) :: extra_files(:)
        integer, intent(in) :: n_extra
        type(lint_finding_t), allocatable, intent(inout) :: findings(:)
        integer, intent(inout) :: n_findings

        character(len=1024), allocatable :: lines(:), lowered(:)
        character(len=256), allocatable :: seen(:)
        integer :: n_lines, n_main, i, n_seen

        allocate (lines(INITIAL_LINT_LINES))
        n_seen = 0

        n_lines = 0
        call append_file_body(filename, lines, n_lines)
        if (n_lines == 0) then
            return
        end if

        ! Append the bodies of any `include 'file'` so a symbol used only inside
        ! an included fragment is not mis-reported as an unused import. Usage
        ! scanning sees the extra lines; use-line detection still fires only on
        ! the main file's own lines (1..n_main). The seen set is shared across
        ! all expansions so each fragment is appended at most once.
        n_main = n_lines
        call append_include_bodies(filename, lines, n_lines, seen, n_seen)

        ! Append sibling module/submodule bodies (and their includes) so imports
        ! consumed only through submodule scope inheritance count as used.
        do i = 1, n_extra
            call append_file_body(trim(extra_files(i)), lines, n_lines)
            call append_include_bodies(trim(extra_files(i)), lines, n_lines, &
                seen, n_seen)
        end do

        allocate (lowered(max(1, n_lines)))
        do i = 1, n_lines
            lowered(i) = to_lower(lines(i))
        end do

        ! A module with no bare `private` statement is default-public: its
        ! USE-associated names are re-exported to anything that uses it, so an
        ! import that looks unused here may still be a deliberate re-export.
        ! Skip such modules. Programs and submodules never re-export, so they
        ! are always linted.
        if (module_reexports_imports(lowered, n_main)) then
            return
        end if

        do i = 1, n_main
            call check_use_line(filename, i, lowered, n_lines, &
                findings, n_findings)
        end do
        deallocate (lines, lowered)
    end subroutine lint_file_ex

    subroutine append_file_body(filename, lines, n_lines)
        !! Append every line of filename to the usage-scan buffer.
        character(len=*), intent(in) :: filename
        character(len=1024), allocatable, intent(inout) :: lines(:)
        integer, intent(inout) :: n_lines

        character(len=1024) :: line
        integer :: u, iostat

        open (newunit=u, file=filename, status='old', iostat=iostat)
        if (iostat /= 0) return
        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            n_lines = n_lines + 1
            call reserve(lines, n_lines)
            lines(n_lines) = line
        end do
        close (u)
    end subroutine append_file_body

    subroutine append_include_bodies(filename, lines, n_lines, seen, n_seen)
        !! Append the body of every `include 'frag'` (resolved relative to the
        !! source's directory) so symbol-usage scanning covers included code.
        !! Expansion is transitive: a fragment that itself includes another is
        !! followed too. seen carries across calls so each fragment is appended
        !! at most once (no duplication when many siblings share includes), which
        !! also breaks circular includes.
        character(len=*), intent(in) :: filename
        character(len=1024), allocatable, intent(inout) :: lines(:)
        integer, intent(inout) :: n_lines
        character(len=256), allocatable, intent(inout) :: seen(:)
        integer, intent(inout) :: n_seen

        character(len=1024) :: line, incpath, dir, search_dir
        character(len=:), allocatable :: incname
        integer :: i, slash, parent_slash, k
        logical :: dup, found

        slash = index(filename, '/', back=.true.)
        dir = ''
        if (slash > 0) dir = filename(1:slash)

        i = 1
        ! Walk every line, including ones appended below, so nested includes are
        ! expanded as they come into view.
        do while (i <= n_lines)
            line = adjustl(lines(i))
            call include_target(line, incname)
            if (.not. allocated(incname)) then
                i = i + 1
                cycle
            end if

            dup = .false.
            do k = 1, n_seen
                if (trim(seen(k)) == trim(incname)) then
                    dup = .true.
                    exit
                end if
            end do
            if (dup) then
                i = i + 1
                cycle
            end if
            n_seen = n_seen + 1
            call reserve(seen, n_seen)
            seen(n_seen) = incname

            search_dir = dir
            found = .false.
            do while (len_trim(search_dir) > 0)
                incpath = trim(search_dir)//trim(incname)
                inquire (file=trim(incpath), exist=found)
                if (found) exit
                parent_slash = 0
                if (len_trim(search_dir) > 1) then
                    parent_slash = index( &
                        search_dir(1:len_trim(search_dir) - 1), '/', back=.true.)
                end if
                if (parent_slash == 0) exit
                search_dir = search_dir(1:parent_slash)
            end do
            if (.not. found) then
                incpath = incname
                inquire (file=trim(incpath), exist=found)
            end if
            if (found) call append_file_body(trim(incpath), lines, n_lines)
            i = i + 1
        end do
    end subroutine append_include_bodies

    logical function module_reexports_imports(lowered, n_main) result(reexports)
        !! True when the file's first program unit is a module (not a submodule
        !! or program) that has no bare `private` statement. Such a module is
        !! default-public, so its USE-associated names are re-exported and must
        !! not be reported as unused.
        character(len=1024), intent(in) :: lowered(:)
        integer, intent(in) :: n_main

        character(len=1024) :: line
        integer :: i, bang
        logical :: is_module, header_seen, has_bare_private

        reexports = .false.
        is_module = .false.
        header_seen = .false.
        has_bare_private = .false.

        do i = 1, n_main
            line = lowered(i)
            call strip_leading(line)
            bang = index(line, '!')
            if (bang > 0) line = line(1:bang - 1)
            call strip_trailing(line)

            if (.not. header_seen) then
                if (starts_with(line, 'submodule')) then
                    return
                else if (starts_with(line, 'module ') .and. &
                        .not. starts_with(line, 'module procedure')) then
                    is_module = .true.
                    header_seen = .true.
                end if
            end if

            if (trim(line) == 'private') has_bare_private = .true.
        end do

        reexports = is_module .and. .not. has_bare_private
    end function module_reexports_imports

    subroutine include_target(line, incname)
        !! Extract frag from Fortran or C-preprocessor include; else unset.
        character(len=*), intent(in) :: line
        character(len=:), allocatable, intent(out) :: incname

        character(len=1) :: q
        integer :: lo, hi

        if (allocated(incname)) deallocate (incname)
        if (.not. starts_with(to_lower(line), 'include ') .and. &
            .not. starts_with(to_lower(line), '#include ')) return
        lo = index(line, "'")
        if (lo == 0) lo = index(line, '"')
        if (lo == 0) return
        q = line(lo:lo)
        hi = index(line(lo + 1:), q)
        if (hi == 0) return
        incname = line(lo + 1:lo + hi - 1)
    end subroutine include_target

    subroutine check_use_line(filename, line_no, lowered, n_lines, &
            findings, n_findings)
        character(len=*), intent(in) :: filename
        integer, intent(in) :: line_no, n_lines
        character(len=1024), intent(in) :: lowered(n_lines)
        type(lint_finding_t), allocatable, intent(inout) :: findings(:)
        integer, intent(inout) :: n_findings

        character(len=1024) :: line
        character(len=MAX_SYM_LEN) :: mod_name, syms(MAX_SYMS)
        character(len=MAX_SYM_LEN) :: local_names(MAX_SYMS)
        integer :: n_syms, only_pos, i
        logical :: used

        line = lowered(line_no)
        call strip_leading(line)

        if (.not. starts_with(line, 'use ') .and. &
            .not. starts_with(line, 'use,')) return
        only_pos = index(line, 'only:')
        if (only_pos == 0) return

        call parse_use_only(line, mod_name, syms, local_names, n_syms)
        if (n_syms == 0) return

        do i = 1, n_syms
            call is_symbol_used(local_names(i), line_no, lowered, n_lines, used)
            if (.not. used) then
                n_findings = n_findings + 1
                call reserve(findings, n_findings)
                findings(n_findings) = lint_finding_t(filename, line_no, mod_name, &
                    syms(i))
            end if
        end do
    end subroutine check_use_line

    subroutine parse_use_only(line, mod_name, syms, local_names, n_syms)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: mod_name
        character(len=MAX_SYM_LEN), intent(out) :: syms(MAX_SYMS)
        character(len=MAX_SYM_LEN), intent(out) :: local_names(MAX_SYMS)
        integer, intent(out) :: n_syms

        integer :: only_pos, comma_pos, arrow_pos, start, i
        character(len=1024) :: after_only, token
        character(len=1024) :: before_only

        mod_name = ''
        n_syms = 0
        syms = ''
        local_names = ''

        only_pos = index(line, 'only:')
        if (only_pos == 0) return

        before_only = line(1:only_pos - 1)
        call strip_leading(before_only)
        ! skip "use" or "use, intrinsic ::"
        i = index(before_only, '::')
        if (i > 0) then
            mod_name = before_only(i + 2:)
        else
            mod_name = before_only(5:)
        end if
        call strip_leading(mod_name)
        ! remove trailing comma
        i = index(mod_name, ',')
        if (i > 0) mod_name = mod_name(1:i - 1)
        call strip_trailing(mod_name)

        after_only = line(only_pos + 5:)
        ! remove comment
        i = index(after_only, '!')
        if (i > 0) after_only = after_only(1:i - 1)
        ! remove continuation &
        i = index(after_only, '&')
        if (i > 0) after_only = after_only(1:i - 1)
        call strip_leading(after_only)
        call strip_trailing(after_only)
        if (len_trim(after_only) == 0) return

        start = 1
        do
            comma_pos = index(after_only(start:), ',')
            if (comma_pos > 0) then
                token = after_only(start:start + comma_pos - 2)
                start = start + comma_pos
            else
                token = after_only(start:)
                start = len_trim(after_only) + 1
            end if

            call strip_leading(token)
            call strip_trailing(token)
            if (len_trim(token) == 0) then
                if (start > len_trim(after_only)) exit
                cycle
            end if

            n_syms = n_syms + 1
            if (n_syms > MAX_SYMS) then
                n_syms = n_syms - 1
                exit
            end if

            arrow_pos = index(token, '=>')
            if (arrow_pos > 0) then
                local_names(n_syms) = trim(token(1:arrow_pos - 1))
                syms(n_syms) = trim(token)
                call strip_trailing(local_names(n_syms))
            else
                syms(n_syms) = trim(token)
                local_names(n_syms) = trim(token)
            end if

            if (start > len_trim(after_only)) exit
        end do
    end subroutine parse_use_only

    subroutine is_symbol_used(sym, use_line, lowered, n_lines, used)
        character(len=*), intent(in) :: sym
        integer, intent(in) :: use_line, n_lines
        character(len=1024), intent(in) :: lowered(n_lines)
        logical, intent(out) :: used

        integer :: i, pos, rel_pos, abs_pos, sym_len
        character(len=1) :: before_ch, after_ch
        character(len=MAX_SYM_LEN) :: search_sym
        logical :: is_operator

        used = .false.
        search_sym = sym
        call strip_leading(search_sym)
        call strip_trailing(search_sym)
        sym_len = len_trim(search_sym)
        is_operator = .false.
        if (sym_len > 10) then
            if (search_sym(1:9) == 'operator(' .and. &
                search_sym(sym_len:sym_len) == ')') then
                is_operator = .true.
                search_sym = search_sym(10:sym_len - 1)
                sym_len = len_trim(search_sym)
            end if
        end if
        if (sym_len == 0) then
            used = .true.
            return
        end if

        do i = 1, n_lines
            if (i == use_line) cycle
            ! skip other use lines (symbol might appear there as import)
            block
                character(len=1024) :: stripped
                stripped = lowered(i)
                call strip_leading(stripped)
                if (starts_with(stripped, 'use ') .or. &
                    starts_with(stripped, 'use,')) cycle
            end block

            pos = 1
            do while (pos <= len_trim(lowered(i)))
                rel_pos = index(lowered(i) (pos:), trim(search_sym))
                if (rel_pos == 0) exit
                abs_pos = pos + rel_pos - 1
                before_ch = ' '
                if (abs_pos > 1) before_ch = lowered(i) (abs_pos - 1:abs_pos - 1)
                after_ch = ' '
                if (abs_pos + sym_len <= len_trim(lowered(i))) &
                    after_ch = lowered(i) (abs_pos + sym_len:abs_pos + sym_len)
                if (is_operator .or. &
                    (is_symbol_boundary_before(lowered(i), abs_pos) .and. &
                    .not. is_ident_char(after_ch))) then
                    used = .true.
                    return
                end if
                pos = abs_pos + 1
            end do
        end do
    end subroutine is_symbol_used

    subroutine collect_fortran_sources(dir, files, n_files)
        !! Collect lowercase and uppercase Fortran sources, excluding generated
        !! and dependency trees. Replaces the find | sort pipeline.
        character(len=*), intent(in) :: dir
        character(len=512), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n_files

        character(len=512), allocatable :: hits(:)
        integer :: n_hits, s, i
        character(len=4), parameter :: suffixes(4) = &
            ['.f90', '.F90', '.f  ', '.F  ']

        call reserve(files, 0)
        n_files = 0
        do s = 1, size(suffixes)
            call fs_collect_files(dir, '', trim(suffixes(s)), '', hits, n_hits)
            call reserve(files, n_files + n_hits)
            do i = 1, n_hits
                if (skip_generated_source(dir, hits(i), .true.)) cycle
                n_files = n_files + 1
                files(n_files) = hits(i)
            end do
        end do
        ! merge-sort not needed for correctness, but keep deterministic order:
        ! each suffix block is already sorted; sort the union by simple insertion.
        do i = 2, n_files
            block
                character(len=512) :: key
                integer :: j
                key = files(i)
                j = i - 1
                do while (j >= 1)
                    if (llt(files(j), key) .or. files(j) == key) exit
                    files(j + 1) = files(j)
                    j = j - 1
                end do
                files(j + 1) = key
            end block
        end do
    end subroutine collect_fortran_sources

    subroutine collect_dependency_sources(dir, files, n_files)
        !! Sources of the dependencies fetched into build/dependencies (fpm)
        !! and build/_deps/NAME-src (CMake FetchContent), without their own
        !! build trees.
        character(len=*), intent(in) :: dir
        character(len=512), allocatable, intent(out) :: files(:)
        integer, intent(out) :: n_files
        character(len=512), allocatable :: roots(:), hits(:)
        character(len=4), parameter :: suffixes(2) = ['.f90', '.F90']
        character(len=*), parameter :: bases(2) = ['build/dependencies', &
            'build/_deps       ']
        integer :: b, k, s, i, n_roots, n_hits, at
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
                do s = 1, size(suffixes)
                    call fs_collect_files(trim(roots(k)), '', trim(suffixes(s)), '', &
                        hits, n_hits)
                    call reserve(files, n_files + n_hits)
                    do i = 1, n_hits
                        if (index(hits(i)(len_trim(roots(k)) + 1:), '/build/') > 0) cycle
                        n_files = n_files + 1
                        files(n_files) = hits(i)
                    end do
                end do
            end do
        end do
    end subroutine collect_dependency_sources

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

    subroutine lint_dir(dir, findings, n_findings)
        character(len=*), intent(in) :: dir
        type(lint_finding_t), allocatable, intent(out) :: findings(:)
        integer, intent(out) :: n_findings

        character(len=512), allocatable :: files(:)
        integer :: n_files

        call collect_fortran_sources(dir, files, n_files)
        call lint_files(dir, files, n_files, findings, n_findings)
    end subroutine lint_dir

    subroutine lint_files(dir, selected, n_selected, findings, n_findings)
        character(len=*), intent(in) :: dir
        character(len=*), intent(in) :: selected(:)
        integer, intent(in) :: n_selected
        type(lint_finding_t), allocatable, intent(out) :: findings(:)
        integer, intent(out) :: n_findings

        character(len=512), allocatable :: files(:), extra(:)
        character(len=128), allocatable :: roots(:)
        type(lint_finding_t), allocatable :: found(:)
        integer :: n_files, i, j, n_extra, n_found

        n_findings = 0
        call reserve(findings, 0)
        call collect_fortran_sources(dir, files, n_files)

        ! Root module identity per file: the module it defines, or for a
        ! submodule its root ancestor module. Files sharing a root form one
        ! scope for unused-import purposes (a submodule sees its module's
        ! imports), so each is linted with the others appended to its usage scan.
        allocate (roots(max(1, n_files)))
        !$omp parallel do schedule(dynamic)
        do i = 1, n_files
            call file_root_module(trim(files(i)), roots(i))
        end do
        !$omp end parallel do

        !$omp parallel private(extra, found, j, n_extra, n_found)
        allocate (extra(max(1, n_files)))
        !$omp do schedule(dynamic) ordered
        do i = 1, n_files
            n_found = 0
            if (path_is_selected(files(i), selected, n_selected)) then
                n_extra = 0
                do j = 1, n_files
                    if (j == i .or. len_trim(roots(i)) == 0) cycle
                    if (roots(j) == roots(i)) then
                        n_extra = n_extra + 1
                        extra(n_extra) = files(j)
                    end if
                end do
                call lint_file_ex(trim(files(i)), extra, n_extra, found, n_found)
            end if
            !$omp ordered
            call reserve(findings, n_findings + n_found)
            do j = 1, n_found
                findings(n_findings + j) = found(j)
            end do
            n_findings = n_findings + n_found
            !$omp end ordered
        end do
        !$omp end do
        !$omp end parallel
    end subroutine lint_files

    logical function path_is_selected(path, selected, n_selected)
        character(len=*), intent(in) :: path
        character(len=*), intent(in) :: selected(:)
        integer, intent(in) :: n_selected

        integer :: i

        path_is_selected = .false.
        do i = 1, min(n_selected, size(selected))
            if (trim(path) == trim(selected(i))) then
                path_is_selected = .true.
                return
            end if
        end do
    end function path_is_selected

    subroutine file_root_module(filename, root)
        !! Root module identity (lowercased): the name of the module the file
        !! defines, or for a `submodule(parent...) name` the root parent module
        !! (the part before any ':'). Empty when the file defines neither.
        character(len=*), intent(in) :: filename
        character(len=*), intent(out) :: root

        character(len=1024) :: line, low
        integer :: u, iostat, lo, hi, colon, scanned

        root = ''
        open (newunit=u, file=filename, status='old', iostat=iostat)
        if (iostat /= 0) return
        scanned = 0
        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            scanned = scanned + 1
            if (scanned > 500) exit
            low = to_lower(line)
            call strip_leading(low)
            if (starts_with(low, 'submodule')) then
                lo = index(low, '(')
                hi = index(low, ')')
                if (lo > 0 .and. hi > lo) then
                    root = adjustl(low(lo + 1:hi - 1))
                    colon = index(root, ':')
                    if (colon > 0) root = root(1:colon - 1)
                    call strip_trailing(root)
                    call strip_leading(root)
                end if
                exit
            else if (starts_with(low, 'module ')) then
                if (.not. starts_with(low, 'module procedure')) then
                    root = adjustl(low(8:))
                    ! keep only the first token (the module name)
                    hi = index(trim(root), ' ')
                    if (hi > 0) root = root(1:hi - 1)
                    call strip_trailing(root)
                end if
                exit
            end if
        end do
        close (u)
    end subroutine file_root_module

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
            call collect_fortran_sources(dir, files, n_files)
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

    function lint_all_json(findings, n_findings, warnings, n_warnings, &
            deep_json, deep_count, deep_error) &
            result(json)
        type(lint_finding_t), intent(in) :: findings(*)
        integer, intent(in) :: n_findings
        type(lint_warning_t), intent(in) :: warnings(*)
        integer, intent(in) :: n_warnings
        character(len=*), intent(in), optional :: deep_json, deep_error
        integer, intent(in), optional :: deep_count
        character(len=:), allocatable :: json

        integer :: i, total, n_emitted

        total = n_findings + n_warnings
        if (present(deep_count)) total = total + deep_count
        json = '{"unused_imports":['

        do i = 1, n_findings
            if (i > 1) json = trim(json)//','
            json = trim(json)//'{"file":"'// &
                trim(json_escape_string(findings(i)%file))//'"'// &
                ',"line":'//trim(json_int(findings(i)%line))// &
                ',"module":"'// &
                trim(json_escape_string(findings(i)%module_name))//'"'// &
                ',"symbol":"'// &
                trim(json_escape_string(findings(i)%symbol))//'"}'
        end do

        json = trim(json)//'],"warnings":['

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

    subroutine lint_fix_dir(dir, n_removed, n_remaining)
        !! Remove unused imports in place across all sources under dir.
        !! Passes repeat while they remove imports. n_remaining is the count still
        !! flagged after fixing (symbols the rewriter could not place, e.g. on a
        !! continuation line rather than the use line itself).
        character(len=*), intent(in) :: dir
        integer, intent(out) :: n_removed, n_remaining

        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, removed_this_pass

        n_removed = 0
        n_remaining = 0
        do
            call lint_dir(dir, findings, n_findings)
            if (n_findings == 0) exit
            call apply_findings(findings, n_findings, removed_this_pass)
            n_removed = n_removed + removed_this_pass
            if (removed_this_pass == 0) exit ! no progress; stop looping
        end do
        call lint_dir(dir, findings, n_findings)
        n_remaining = n_findings
    end subroutine lint_fix_dir

    subroutine apply_findings(findings, n_findings, n_removed)
        !! Apply findings file by file. lint_dir emits findings grouped by file
        !! (sources are scanned in sorted order), so equal-file findings are
        !! contiguous.
        type(lint_finding_t), intent(in) :: findings(:)
        integer, intent(in) :: n_findings
        integer, intent(out) :: n_removed

        integer :: i, j, removed_file

        n_removed = 0
        i = 1
        do while (i <= n_findings)
            j = i
            do while (j < n_findings)
                if (trim(findings(j + 1)%file) /= trim(findings(i)%file)) exit
                j = j + 1
            end do
            call fix_one_file(trim(findings(i)%file), findings(i:j), removed_file)
            n_removed = n_removed + removed_file
            i = j + 1
        end do
    end subroutine apply_findings

    subroutine fix_one_file(filename, ff, n_removed)
        character(len=*), intent(in) :: filename
        type(lint_finding_t), intent(in) :: ff(:)
        integer, intent(out) :: n_removed

        character(len=1024), allocatable :: lines(:)
        logical, allocatable :: drop(:), handled(:)
        character(len=MAX_SYM_LEN) :: flagged(MAX_SYMS)
        integer :: n_lines, u, iostat, i, k, nflag, removed_here, target_line, got
        character(len=:), allocatable :: newline
        logical :: delete_line, changed

        n_removed = 0
        allocate (lines(20000), drop(20000), handled(20000))
        drop = .false.
        handled = .false.
        n_lines = 0
        open (newunit=u, file=filename, status='old', iostat=iostat)
        if (iostat /= 0) then
            deallocate (lines, drop, handled)
            return
        end if
        do
            if (n_lines >= size(lines)) call grow_fix_buffers(lines, drop, handled)
            got = 0
            read (u, '(a)', advance='no', size=got, iostat=iostat) lines(n_lines + 1)
            if (is_iostat_end(iostat) .and. got == 0) exit
            if (iostat == 0) then
                ! The record did not end within the buffer: rewriting would cut it.
                close (u)
                write (error_unit, '(a,i0,a)') 'fo lint --fix: '//trim(filename)// &
                    ': line longer than ', len(lines), ' characters, file left unchanged'
                deallocate (lines, drop, handled)
                return
            end if
            if (.not. (is_iostat_eor(iostat) .or. is_iostat_end(iostat))) then
                close (u)
                deallocate (lines, drop, handled)
                return
            end if
            n_lines = n_lines + 1
            if (is_iostat_end(iostat)) exit
        end do
        close (u)

        changed = .false.
        do i = 1, size(ff)
            target_line = ff(i)%line
            if (target_line < 1 .or. target_line > n_lines) cycle
            if (handled(target_line)) cycle
            handled(target_line) = .true.

            ! A use line may carry several unused symbols; gather them all and
            ! rewrite the line once.
            nflag = 0
            do k = 1, size(ff)
                if (ff(k)%line /= target_line) cycle
                if (nflag >= MAX_SYMS) exit
                nflag = nflag + 1
                flagged(nflag) = normalize_sym(ff(k)%symbol)
            end do

            call rewrite_use_line(lines(target_line), flagged, nflag, newline, &
                delete_line, removed_here)
            if (removed_here == 0) cycle
            n_removed = n_removed + removed_here
            changed = .true.
            if (delete_line) then
                drop(target_line) = .true.
            else
                lines(target_line) = newline
            end if
        end do

        if (changed) then
            open (newunit=u, file=filename, status='replace', iostat=iostat)
            if (iostat == 0) then
                do i = 1, n_lines
                    if (drop(i)) cycle
                    write (u, '(a)') trim(lines(i))
                end do
                close (u)
            end if
        end if
        deallocate (lines, drop, handled)
    end subroutine fix_one_file

    subroutine grow_fix_buffers(lines, drop, handled)
        character(len=1024), allocatable, intent(inout) :: lines(:)
        logical, allocatable, intent(inout) :: drop(:), handled(:)
        character(len=1024), allocatable :: more_lines(:)
        logical, allocatable :: more_flags(:)
        integer :: n

        n = size(lines)
        allocate (more_lines(2*n))
        more_lines(1:n) = lines
        call move_alloc(more_lines, lines)
        allocate (more_flags(2*n))
        more_flags = .false.
        more_flags(1:n) = drop
        call move_alloc(more_flags, drop)
        allocate (more_flags(2*n))
        more_flags = .false.
        more_flags(1:n) = handled
        call move_alloc(more_flags, handled)
    end subroutine grow_fix_buffers

    subroutine rewrite_use_line(orig, flagged, nflag, newline, delete_line, &
            n_removed)
        !! Drop the flagged symbols from a `use ..., only:` line, preserving the
        !! module prefix, indentation, a trailing continuation '&', and any
        !! trailing comment. delete_line is set when the only-list becomes empty
        !! and the statement does not continue onto the next line.
        character(len=*), intent(in) :: orig
        character(len=MAX_SYM_LEN), intent(in) :: flagged(:)
        integer, intent(in) :: nflag
        character(len=:), allocatable, intent(out) :: newline
        logical, intent(out) :: delete_line
        integer, intent(out) :: n_removed

        character(len=1024) :: lowered, rest, comment, token
        character(len=:), allocatable :: prefix, kept
        integer :: op, cpos, start, comma_pos, i
        logical :: drop_tok, has_amp

        newline = ''
        delete_line = .false.
        n_removed = 0

        lowered = to_lower(orig)
        op = index(lowered, 'only:')
        if (op == 0) return
        prefix = orig(1:op + 4) ! through the ':' of 'only:'
        rest = orig(op + 5:)

        comment = ''
        cpos = index(rest, '!')
        if (cpos > 0) then
            comment = rest(cpos:)
            rest = rest(1:cpos - 1)
        end if

        has_amp = .false.
        call strip_trailing(rest)
        if (len_trim(rest) > 0) then
            if (rest(len_trim(rest):len_trim(rest)) == '&') then
                has_amp = .true.
                rest(len_trim(rest):len_trim(rest)) = ' '
            end if
        end if

        kept = ''
        start = 1
        do
            if (start > len_trim(rest)) exit
            comma_pos = index(rest(start:), ',')
            if (comma_pos > 0) then
                token = rest(start:start + comma_pos - 2)
                start = start + comma_pos
            else
                token = rest(start:)
                start = len_trim(rest) + 1
            end if
            call strip_leading(token)
            call strip_trailing(token)
            if (len_trim(token) == 0) cycle
            drop_tok = .false.
            do i = 1, nflag
                if (normalize_sym(token) == flagged(i)) then
                    drop_tok = .true.
                    exit
                end if
            end do
            if (drop_tok) then
                n_removed = n_removed + 1
            else if (len_trim(kept) == 0) then
                kept = trim(token)
            else
                kept = kept//', '//trim(token)
            end if
        end do

        if (n_removed == 0) return

        if (len_trim(kept) == 0 .and. .not. has_amp) then
            delete_line = .true.
            return
        end if

        if (len_trim(kept) == 0) then
            ! Whole first-line list removed but the statement continues; the
            ! continuation supplies the remaining symbols.
            newline = trim(prefix)//' &'
        else if (has_amp) then
            ! Kept symbols precede a continuation, so the list needs its
            ! trailing comma before '&'.
            newline = trim(prefix)//' '//trim(kept)//', &'
        else
            newline = trim(prefix)//' '//trim(kept)
        end if
        if (len_trim(comment) > 0) newline = newline//' '//trim(comment)
    end subroutine rewrite_use_line

    function normalize_sym(s) result(norm)
        !! Lowercase and strip all blanks so renames compare regardless of the
        !! spacing around '=>'.
        character(len=*), intent(in) :: s
        character(len=MAX_SYM_LEN) :: norm

        character(len=len(s)) :: low
        integer :: i, k

        low = to_lower(s)
        norm = ''
        k = 0
        do i = 1, len_trim(low)
            if (low(i:i) == ' ' .or. low(i:i) == char(9)) cycle
            k = k + 1
            if (k > MAX_SYM_LEN) exit
            norm(k:k) = low(i:i)
        end do
    end function normalize_sym

end module fo_lint
