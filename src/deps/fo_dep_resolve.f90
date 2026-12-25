module fo_dep_resolve
    !! Resolve a project's dependency closure to the set of library source
    !! directories fo must compile alongside the project's own sources.
    !!
    !! Path, acquired Git, and configured local-registry sources share the
    !! native closure and compilation route. The root's regular selections
    !! shadow downstream declarations; downstream dev edges are excluded.
    use fo_fpm_config, only: fpm_config_t, fpm_dep_t, fpm_config_parse, &
        fpm_config_allocate, dep_kind, &
        DEP_PATH, DEP_GIT, DEP_REGISTRY, add_link_lib, merge_provider_link_flags
    use fo_registry, only: registry_resolve
    use fo_fs, only: fs_native_path, fs_path_root_len, fs_is_windows, &
        fs_path_has_drive, fs_identity
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fo_reserve, only: grown_size
    implicit none
    private
    public :: resolved_src_t, resolve_dep_srcs, resolve_dev_dep_srcs
    public :: normalize_path, join_path
    public :: merge_dep_link_libs

    type :: resolved_src_t
        character(len=256) :: name = ''
        character(len=512) :: dir = '' ! absolute dep root (dedup key)
        character(len=512) :: src_dir = '' ! absolute dir holding library sources
        integer :: kind = DEP_PATH
        logical :: registry_latest = .false.
    end type resolved_src_t

contains

    subroutine resolve_dep_srcs(project_dir, out, n_out, n_unresolved, ierr)
        !! Collect regular native dependency sources for this project.
        !! Missing Git checkouts are counted; registry/config errors are explicit.
        !! out excludes the root project's own sources.
        character(len=*), intent(in) :: project_dir
        type(resolved_src_t), allocatable, intent(out) :: out(:)
        integer, intent(out) :: n_out, n_unresolved, ierr

        type(fpm_config_t), allocatable :: root_config
        character(len=512) :: root

        allocate (out(0))
        n_out = 0
        n_unresolved = 0
        ierr = 0
        call normalize_path(project_dir, root)
        call fpm_config_allocate(root_config)
        call fpm_config_parse(root, root_config, ierr)
        if (ierr /= 0) return
        call walk(root, out, n_out, n_unresolved, ierr, 0, &
            root_config, .true.)
    end subroutine resolve_dep_srcs

    subroutine resolve_dev_dep_srcs(project_dir, out, n_out, ierr)
        !! Collect dev-dependency library source dirs for the test build.
        !! Path dev-deps resolve to their local dir; acquired external deps
        !! resolve to the fpm bootstrapped layout build/dependencies/<name>.
        !! Each dev-dep's regular dependency closure is included for tests.
        character(len=*), intent(in) :: project_dir
        type(resolved_src_t), allocatable, intent(out) :: out(:)
        integer, intent(out) :: n_out, ierr

        type(fpm_config_t), allocatable :: cfg
        character(len=512) :: root, dep_dir
        integer :: i, k, kind, n_unresolved
        logical :: seen

        allocate (out(0))
        n_out = 0
        ierr = 0
        call fpm_config_allocate(cfg)
        call normalize_path(project_dir, root)
        call fpm_config_parse(root, cfg, ierr)
        if (ierr /= 0) return

        n_unresolved = 0
        do i = 1, cfg%n_dev_deps
            if (any(cfg%deps(:cfg%n_deps)%name == cfg%dev_deps(i)%name)) cycle
            kind = dep_kind(cfg%dev_deps(i))
            if (kind == DEP_PATH) then
                call resolve_path_dep(root, trim(cfg%dev_deps(i)%path), dep_dir)
            else if (kind == DEP_REGISTRY) then
                call registry_resolve(cfg%dev_deps(i), root, dep_dir, ierr)
                if (ierr /= 0) return
            else
                dep_dir = trim(root)//'/build/dependencies/'// &
                    trim(cfg%dev_deps(i)%name)
            end if
            seen = .false.
            do k = 1, n_out
                if (same_directory(out(k)%dir, dep_dir)) then
                    seen = .true.
                    exit
                end if
            end do
            if (.not. seen) then
                call record_dep_src(cfg%dev_deps(i)%name, dep_dir, out, n_out, &
                    kind, ierr)
                if (ierr /= 0) return
                if (kind == DEP_REGISTRY) out(n_out)%registry_latest = &
                    .not. cfg%dev_deps(i)%registry_v_seen
                call walk(dep_dir, out, n_out, n_unresolved, ierr, &
                    1, cfg, .false.)
                if (ierr /= 0) return
            end if
        end do
        if (n_unresolved > 0) then
            write (error_unit, '(a,i0,a)') 'fo: ', n_unresolved, &
                ' dev-dependency closure entries are unresolved'
            ierr = 1
        end if
    end subroutine resolve_dev_dep_srcs

    subroutine merge_dep_link_libs(project_dir, config)
        !! Add dependency link entries and OpenMP requirements to the root config.
        !!
        !! fo compiles a dependency's C and C++ sources into the same archive as
        !! the project's, so the final link line needs whatever those sources
        !! need: for a C++ shim that is at least stdc++, without which the link
        !! fails on __gxx_personality_v0 rather than on anything the caller
        !! wrote. Requiring the consumer to restate the dependency's link list
        !! makes the dependency's own manifest decorative and breaks as soon as
        !! the dependency adds a library.
        !!
        !! Dev-dependencies are included because their sources are compiled into
        !! the test build. Only path deps are walked; a git or registry dep that
        !! has not been acquired has no manifest to read.
        character(len=*), intent(in) :: project_dir
        type(fpm_config_t), intent(inout) :: config

        type(resolved_src_t), allocatable :: deps(:), devs(:)
        type(fpm_config_t), allocatable :: dcfg
        integer :: n_deps, n_devs, n_unresolved, ierr, i, j

        call resolve_dep_srcs(project_dir, deps, n_deps, n_unresolved, ierr)
        if (ierr /= 0) n_deps = 0
        call resolve_dev_dep_srcs(project_dir, devs, n_devs, ierr)
        if (ierr /= 0) n_devs = 0

        call fpm_config_allocate(dcfg)
        do i = 1, n_deps
            call fpm_config_parse(trim(deps(i)%dir), dcfg, ierr)
            if (ierr /= 0) cycle
            config%openmp = config%openmp .or. dcfg%openmp
            call merge_provider_link_flags(dcfg, config)
            do j = 1, dcfg%n_link_libs
                call add_link_lib(config, trim(dcfg%link_libs(j)))
            end do
        end do
        do i = 1, n_devs
            call fpm_config_parse(trim(devs(i)%dir), dcfg, ierr)
            if (ierr /= 0) cycle
            config%openmp = config%openmp .or. dcfg%openmp
            call merge_provider_link_flags(dcfg, config)
            do j = 1, dcfg%n_link_libs
                call add_link_lib(config, trim(dcfg%link_libs(j)))
            end do
        end do
    end subroutine merge_dep_link_libs

    recursive subroutine walk(dir, out, n_out, n_unresolved, &
            ierr, depth, root_config, root_walked)
        !! root_walked is true when the root's own entries are walked as well,
        !! and then they count a missing Git or registry provider. A nested edge
        !! shadowed by one is not counted again. Dev-dependency closures never
        !! walk the root's entries, so there the shadowed edge is the one count.
        character(len=*), intent(in) :: dir
        type(resolved_src_t), allocatable, intent(inout) :: out(:)
        integer, intent(inout) :: n_out, n_unresolved
        integer, intent(out) :: ierr
        integer, intent(in) :: depth
        type(fpm_config_t), intent(in) :: root_config
        logical, intent(in) :: root_walked

        type(fpm_config_t), allocatable :: cfg
        integer :: i, k, kind, root_kind
        character(len=512) :: dep_dir, dep_src
        character(len=512) :: edge_base
        type(fpm_dep_t) :: selected
        logical :: seen, shadowed

        ierr = 0
        if (depth > 64) then
            write (error_unit, '(a)') 'fo: dependency nesting exceeds 64 at '// &
                trim(dir)
            ierr = 1
            return
        end if
        call fpm_config_allocate(cfg)
        call fpm_config_parse(dir, cfg, ierr)
        if (ierr /= 0) then
            write (error_unit, '(a)') 'fo: invalid dependency manifest '// &
                trim(dir)//'/fpm.toml'
            return
        end if

        do i = 1, cfg%n_deps
            selected = cfg%deps(i)
            edge_base = dir
            shadowed = .false.
            if (depth > 0) then
                do k = 1, root_config%n_deps
                    if (trim(root_config%deps(k)%name) /= trim(selected%name)) cycle
                    selected = root_config%deps(k)
                    edge_base = root_config%project_dir
                    shadowed = .true.
                    exit
                end do
            end if
            kind = dep_kind(selected)
            root_kind = kind
            if (kind == DEP_PATH) then
                call resolve_path_dep(edge_base, trim(selected%path), dep_dir)
            else if (kind == DEP_GIT) then
                dep_dir = trim(root_config%project_dir)// &
                    '/build/dependencies/'//trim(selected%name)
            else
                call registry_resolve(selected, root_config%project_dir, dep_dir, ierr)
                if (ierr /= 0) return
            end if
            if (.not. has_manifest(dep_dir)) then
                if (root_kind == DEP_GIT) then
                    if (.not. shadowed .or. .not. root_walked) &
                        n_unresolved = n_unresolved + 1
                end if
                if (root_kind == DEP_PATH) then
                    write (error_unit, '(a)') 'fo: missing dependency manifest '// &
                        trim(dep_dir)//'/fpm.toml'
                    ierr = 1
                    return
                end if
                cycle
            end if
            seen = .false.
            do k = 1, n_out
                if (same_directory(out(k)%dir, dep_dir)) then
                    seen = .true.
                    exit
                end if
            end do
            ! Record the dep's library source dir (its own source-dir setting),
            ! then recurse into the dep for its transitive dependencies. Dedup
            ! on the resolved root so a diamond is compiled once.
            if (.not. seen) then
                call record_dep_src(cfg%deps(i)%name, dep_dir, out, n_out, &
                    root_kind, ierr)
                if (ierr /= 0) return
                if (kind == DEP_REGISTRY) out(n_out)%registry_latest = &
                    .not. selected%registry_v_seen
                call walk(dep_dir, out, n_out, n_unresolved, &
                    ierr, depth + 1, root_config, root_walked)
                if (ierr /= 0) return
            end if
        end do
    end subroutine walk

    subroutine record_dep_src(name, dep_dir, out, n_out, kind, ierr)
        character(len=*), intent(in) :: name, dep_dir
        type(resolved_src_t), allocatable, intent(inout) :: out(:)
        integer, intent(inout) :: n_out
        integer, intent(in), optional :: kind
        integer, intent(out) :: ierr

        type(fpm_config_t), allocatable :: dcfg
        integer :: derr
        character(len=512) :: src

        ierr = 0
        call fpm_config_allocate(dcfg)
        call fpm_config_parse(dep_dir, dcfg, derr)
        ierr = derr
        if (ierr /= 0) then
            write (error_unit, '(a)') 'fo: invalid dependency manifest '// &
                trim(dep_dir)//'/fpm.toml'
            return
        end if
        if (present(kind)) then
            if (kind == DEP_REGISTRY) then
                if (trim(dcfg%name) /= trim(name)) then
                    write (error_unit, '(a)') 'fo: registry package name mismatch: '// &
                        trim(name)//' resolved manifest '//trim(dcfg%name)
                    ierr = 1
                    return
                end if
            end if
        end if
        if (len_trim(dcfg%source_dir) > 0) then
            src = trim(dep_dir)//'/'//trim(dcfg%source_dir)
        else
            src = trim(dep_dir)//'/src'
        end if
        n_out = n_out + 1
        call reserve_sources(out, n_out)
        out(n_out)%name = trim(name)
        out(n_out)%dir = trim(dep_dir)
        out(n_out)%src_dir = trim(src)
        out(n_out)%kind = DEP_PATH
        if (present(kind)) out(n_out)%kind = kind
    end subroutine record_dep_src

    subroutine reserve_sources(list, needed)
        type(resolved_src_t), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        type(resolved_src_t), allocatable :: grown(:)

        if (needed <= size(list)) return
        allocate (grown(grown_size(size(list), needed)))
        grown(:size(list)) = list
        call move_alloc(grown, list)
    end subroutine reserve_sources

    subroutine resolve_path_dep(base, rel, out)
        character(len=*), intent(in) :: base, rel
        character(len=*), intent(out) :: out
        character(len=512) :: primary_root, candidate
        logical :: found

        call join_path(base, rel, out)
        if (has_manifest(out)) return
        call linked_worktree_primary_root(base, primary_root, found)
        if (.not. found) return
        call join_path(primary_root, rel, candidate)
        if (has_manifest(candidate)) out = candidate
    end subroutine resolve_path_dep

    logical function has_manifest(dir)
        character(len=*), intent(in) :: dir

        inquire (file=trim(dir)//'/fpm.toml', exist=has_manifest)
    end function has_manifest

    subroutine linked_worktree_primary_root(project_dir, primary_root, found)
        character(len=*), intent(in) :: project_dir
        character(len=*), intent(out) :: primary_root
        logical, intent(out) :: found
        character(len=1024) :: line
        character(len=512) :: git_dir, normalized_git_dir
        integer :: unit, ios, marker
        logical :: git_dir_exists

        primary_root = ''
        found = .false.
        open (newunit=unit, file=trim(project_dir)//'/.git', status='old', &
            action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) line
        close (unit)
        if (ios /= 0) return
        if (index(line, 'gitdir: ') /= 1) return

        git_dir = adjustl(line(9:))
        if (git_dir(1:1) /= '/') then
            call join_path(project_dir, trim(git_dir), normalized_git_dir)
        else
            call normalize_path(git_dir, normalized_git_dir)
        end if
        marker = index(trim(normalized_git_dir), '/.git/worktrees/')
        if (marker <= 1) return
        if (len_trim(normalized_git_dir) < marker + 16) return
        inquire (file=trim(normalized_git_dir), exist=git_dir_exists)
        if (.not. git_dir_exists) return
        primary_root = normalized_git_dir(:marker - 1)
        found = .true.
    end subroutine linked_worktree_primary_root

    logical function same_directory(first, second) result(same)
        character(len=*), intent(in) :: first, second
        integer(8) :: first_device, first_inode, second_device, second_inode
        logical :: first_ok, second_ok

        same = trim(first) == trim(second)
        if (same .or. .not. fs_is_windows()) return
        call fs_identity(first, first_device, first_inode, first_ok)
        if (.not. first_ok) return
        call fs_identity(second, second_device, second_inode, second_ok)
        if (second_ok) same = first_device == second_device .and. &
            first_inode == second_inode
    end function same_directory

    subroutine join_path(base, rel, out)
        !! Resolve relative paths while preserving Windows drive and share roots.
        character(len=*), intent(in) :: base, rel
        character(len=*), intent(out) :: out
        character(len=:), allocatable :: native_base, native_rel
        integer :: root

        native_base = fs_native_path(base)
        native_rel = fs_native_path(rel)
        if (len(native_rel) == 0) then
            call normalize_path(native_base, out)
            return
        end if
        root = fs_path_root_len(native_rel)
        if (root > 0) then
            if (fs_is_windows() .and. root == 1) then
                root = fs_path_root_len(native_base)
                if (root >= 3) then
                    call normalize_path(native_base(:root)//native_rel(2:), out)
                    return
                end if
            end if
            call normalize_path(native_rel, out)
        else
            call normalize_path(native_base//'/'//native_rel, out)
        end if
    end subroutine join_path

    subroutine normalize_path(path, out)
        !! Collapse lexical segments without escaping a native drive/share root.
        !! Relative leading '..' survives; Unicode and case bytes stay intact.
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: out
        character(len=256) :: segs(128)
        integer :: nseg, i, start, n, root
        logical :: rooted, at_sep
        character(len=:), allocatable :: p

        p = fs_native_path(trim(adjustl(path)))
        n = len(p)
        root = fs_path_root_len(p)
        rooted = root > 0
        if (fs_path_has_drive(p)) rooted = root == 3
        nseg = 0
        start = root + 1
        do i = start, n + 1
            at_sep = i > n
            if (.not. at_sep) at_sep = p(i:i) == '/'
            if (at_sep) then
                if (i > start) call push_seg(p(start:i - 1), segs, nseg, rooted)
                start = i + 1
            end if
        end do
        out = p(:root)
        if (fs_is_windows() .and. root > 3) then
            if (out(root:root) /= '/') out = trim(out)//'/'
        end if
        do i = 1, nseg
            if (len_trim(out) > 0) then
                n = len_trim(out)
                if (out(n:n) /= '/') then
                    if (.not. (i == 1 .and. root == 2 .and. &
                               fs_path_has_drive(p))) out = trim(out)//'/'
                end if
            end if
            out = trim(out)//trim(segs(i))
        end do
        if (len_trim(out) == 0) out = '.'
    end subroutine normalize_path

    subroutine push_seg(seg, segs, nseg, rooted)
        character(len=*), intent(in) :: seg
        character(len=256), intent(inout) :: segs(128)
        integer, intent(inout) :: nseg
        logical, intent(in) :: rooted

        if (trim(seg) == '.') return
        if (trim(seg) == '..') then
            if (nseg > 0) then
                if (trim(segs(nseg)) /= '..') then
                    nseg = nseg - 1
                    return
                end if
            end if
            if (rooted) return
            ! Relative leading parents cannot collapse.
            if (nseg < 128) then
                nseg = nseg + 1
                segs(nseg) = '..'
            end if
            return
        end if
        if (nseg < 128) then
            nseg = nseg + 1
            segs(nseg) = trim(seg)
        end if
    end subroutine push_seg

end module fo_dep_resolve
