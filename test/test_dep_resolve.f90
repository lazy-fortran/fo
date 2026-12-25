program test_dep_resolve
    !! Path-dependency closure resolution: transitive walk, dedup of a diamond,
    !! source-dir from the dep's own manifest, and path normalization.
    use, intrinsic :: iso_c_binding, only: c_int, c_char, c_null_char
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_dep_resolve, only: resolved_src_t, resolve_dep_srcs, &
        normalize_path, join_path, merge_dep_link_libs
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse
    use fo_process, only: process_getpid
    use fo_fs, only: fs_make_dir, fs_remove_tree
    implicit none
    integer :: n_pass, n_fail

    interface
        integer(c_int) function c_creat(path, mode) bind(C, name='creat')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
        end function c_creat

        integer(c_int) function c_dup(descriptor) bind(C, name='dup')
            import :: c_int
            integer(c_int), value :: descriptor
        end function c_dup

        integer(c_int) function c_dup2(old_descriptor, new_descriptor) &
                bind(C, name='dup2')
            import :: c_int
            integer(c_int), value :: old_descriptor, new_descriptor
        end function c_dup2

        integer(c_int) function c_close(descriptor) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: descriptor
        end function c_close
    end interface

    n_pass = 0
    n_fail = 0

    call test_normalize()
    call test_join()
    call test_transitive_and_dedup()
    call test_large_closure()
    call test_root_external_dep_shadows_transitive_path()
    call test_registry_counted_unresolved()
    call test_linked_worktree_fallback()
    call test_direct_path_wins_in_worktree()
    call test_malformed_git_pointer_keeps_direct_path()
    call test_missing_gitdir_keeps_direct_path()
    call test_directory_git_keeps_direct_path()
    call test_dep_link_libs_propagate()

    write (output_unit, '(a,i0,a,i0,a)') 'dep_resolve: ', n_pass, ' pass, ', &
        n_fail, ' fail'
    if (n_fail > 0) stop 1

contains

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

    subroutine test_normalize()
        character(len=512) :: out

        call normalize_path('/a/b/../c', out)
        call assert(trim(out) == '/a/c', 'collapse a/b/../c -> /a/c')
        call normalize_path('/a/./b/', out)
        call assert(trim(out) == '/a/b', 'drop . segment and trailing slash')
        call normalize_path('/a/b/c/../../d', out)
        call assert(trim(out) == '/a/d', 'collapse two levels')
    end subroutine test_normalize

    subroutine test_join()
        character(len=512) :: out

        call join_path('/proj', '../dep', out)
        call assert(trim(out) == '/dep', 'join relative ../dep against /proj')
        call join_path('/proj', '/abs/dep', out)
        call assert(trim(out) == '/abs/dep', 'absolute rel wins')
    end subroutine test_join

    subroutine test_transitive_and_dedup()
        !! root -> a (path), root -> b (path), a -> b (path). b must appear once.
        character(len=512) :: base, root, da, db
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr, i, n_b

        call make_tmp('fo_test_resolve', base)
        root = trim(base)//'/root'
        da = trim(base)//'/a'
        db = trim(base)//'/b'
        call mkproj(root, '[dependencies]'//new_line('a')// &
            'a = { path = "../a" }'//new_line('a')//'b = { path = "../b" }')
        call mkproj(da, '[dependencies]'//new_line('a')//'b = { path = "../b" }')
        call mkproj(db, '')
        ! give each a src dir so record_dep_src resolves a real source-dir
        call fs_make_dir(trim(da)//'/src')
        call fs_make_dir(trim(db)//'/src')

        call resolve_dep_srcs(trim(root), out, n_out, n_unres, ierr)
        call assert(ierr == 0, 'resolve succeeds')
        call assert(n_out == 2, 'two distinct path deps (diamond deduped)')
        n_b = 0
        do i = 1, n_out
            if (index(out(i)%src_dir, '/b/src') > 0) n_b = n_b + 1
        end do
        call assert(n_b == 1, 'shared dep b compiled once')
    end subroutine test_transitive_and_dedup

    subroutine test_large_closure()
        !! Every one of 300 path dependencies is resolved.
        integer, parameter :: MANY = 300
        character(len=512) :: base
        character(len=:), allocatable :: block
        character(len=8) :: number
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr, i

        call make_tmp('fo_test_resolve_large', base)
        block = '[dependencies]'
        do i = 1, MANY
            write (number, '(i0)') i
            block = block//new_line('a')//'p'//trim(number)// &
                ' = { path = "../p'//trim(number)//'" }'
            call mkproj(trim(base)//'/p'//trim(number), '')
        end do
        call mkproj(trim(base)//'/root', block)
        call resolve_dep_srcs(trim(base)//'/root', out, n_out, n_unres, ierr)
        call assert(ierr == 0 .and. n_out == MANY, 'all 300 packages are resolved')
        if (n_out == MANY) call assert(trim(out(MANY)%name) == 'p300', &
            'the last package is kept')
        call fs_remove_tree(trim(base))
    end subroutine test_large_closure

    subroutine test_root_external_dep_shadows_transitive_path()
        !! fpm resolves a same-named transitive path provider through the
        !! root's direct Git provider, so fo must compile that provider once.
        character(len=512) :: base, root, da, shadow
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr

        call make_tmp('fo_test_resolve_shadow', base)
        root = trim(base)//'/root'
        da = trim(base)//'/a'
        shadow = trim(base)//'/shadow'
        call mkproj(root, '[dependencies]'//new_line('a')// &
            'a = { path = "../a" }'//new_line('a')// &
            'shadow = { git = "https://example.invalid/shadow" }')
        call mkproj(da, '[dependencies]'//new_line('a')// &
            'shadow = { path = "../shadow" }')
        call mkproj(shadow, '')

        call resolve_dep_srcs(trim(root), out, n_out, n_unres, ierr)
        call assert(ierr == 0, 'overlapping dependency closure resolves')
        call assert(n_out == 1, 'root external dep suppresses transitive path copy')
        call assert(trim(out(1)%name) == 'a', 'unshadowed path dependency remains')
        call assert(n_unres == 1, 'root external dep remains unresolved once')
    end subroutine test_root_external_dep_shadows_transitive_path

    subroutine test_registry_counted_unresolved()
        !! A registry/version dep is not a path dep: it is counted as unresolved
        !! and contributes no source dir here.
        character(len=512) :: base, root
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr

        call make_tmp('fo_test_resolve_reg', base)
        root = trim(base)//'/root'
        call mkproj(root, '[dependencies]'//new_line('a')//'stdlib = "*"')
        call resolve_dep_srcs(trim(root), out, n_out, n_unres, ierr)
        call assert(ierr == 0, 'resolve with registry dep succeeds')
        call assert(n_out == 0, 'registry dep yields no path source dir')
        call assert(n_unres == 1, 'registry dep counted as unresolved')
    end subroutine test_registry_counted_unresolved

    subroutine test_linked_worktree_fallback()
        character(len=512) :: base, primary, sibling, worktree
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr

        call make_tmp('fo_test_worktree_dep', base)
        primary = trim(base)//'/main/app'
        sibling = trim(base)//'/main/lib'
        worktree = trim(base)//'/worktrees/x'
        call mkproj(primary, '')
        call mkproj(sibling, '')
        call mkproj(worktree, '[dependencies]'//new_line('a')// &
            'lib = { path = "../lib" }')
        call write_git_pointer(worktree, primary)

        call resolve_dep_srcs(worktree, out, n_out, n_unres, ierr)
        call assert(ierr == 0, 'linked worktree dependency resolves')
        call assert(n_out == 1, 'linked worktree finds one dependency')
        call assert(trim(out(1)%dir) == trim(sibling), &
            'missing direct sibling falls back to primary checkout sibling')
    end subroutine test_linked_worktree_fallback

    subroutine test_direct_path_wins_in_worktree()
        character(len=512) :: base, primary, primary_dep, direct_dep, worktree
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr

        call make_tmp('fo_test_worktree_direct', base)
        primary = trim(base)//'/main/app'
        primary_dep = trim(base)//'/main/lib'
        worktree = trim(base)//'/worktrees/app-wt'
        direct_dep = trim(base)//'/worktrees/lib'
        call mkproj(primary, '')
        call mkproj(primary_dep, '')
        call mkproj(direct_dep, '')
        call mkproj(worktree, '[dependencies]'//new_line('a')// &
            'lib = { path = "../lib" }')
        call write_git_pointer(worktree, primary)

        call resolve_dep_srcs(worktree, out, n_out, n_unres, ierr)
        call assert(ierr == 0, 'direct worktree dependency resolves')
        call assert(trim(out(1)%dir) == trim(direct_dep), &
            'existing manifest-relative dependency remains authoritative')
    end subroutine test_direct_path_wins_in_worktree

    subroutine test_malformed_git_pointer_keeps_direct_path()
        character(len=512) :: base, worktree, expected
        character(len=1024) :: diagnostic
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr, unit

        call make_tmp('fo_test_worktree_bad_git', base)
        worktree = trim(base)//'/worktrees/app-wt'
        expected = trim(base)//'/worktrees/lib'
        call mkproj(worktree, '[dependencies]'//new_line('a')// &
            'lib = { path = "../lib" }')
        open (newunit=unit, file=trim(worktree)//'/.git', status='replace')
        write (unit, '(a)') 'not a gitdir pointer'
        close (unit)

        call resolve_with_diagnostic(worktree, out, n_out, n_unres, ierr, &
            diagnostic)
        call assert(ierr /= 0, 'malformed git pointer fails resolution')
        call assert(reports_missing_manifest(diagnostic, expected), &
            'malformed git pointer names the missing direct path dependency')
    end subroutine test_malformed_git_pointer_keeps_direct_path

    subroutine test_missing_gitdir_keeps_direct_path()
        character(len=512) :: base, worktree, expected
        character(len=1024) :: diagnostic
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr, unit

        call make_tmp('fo_test_worktree_missing_gitdir', base)
        worktree = trim(base)//'/worktrees/app-wt'
        expected = trim(base)//'/worktrees/lib'
        call mkproj(worktree, '[dependencies]'//new_line('a')// &
            'lib = { path = "../lib" }')
        open (newunit=unit, file=trim(worktree)//'/.git', status='replace')
        write (unit, '(a)') 'gitdir: '//trim(base)// &
            '/main/app/.git/worktrees/missing'
        close (unit)

        call resolve_with_diagnostic(worktree, out, n_out, n_unres, ierr, &
            diagnostic)
        call assert(ierr /= 0 .and. reports_missing_manifest(diagnostic, &
            expected), 'nonexistent gitdir target fails naming the direct path')
    end subroutine test_missing_gitdir_keeps_direct_path

    subroutine test_directory_git_keeps_direct_path()
        character(len=512) :: base, worktree, expected
        character(len=1024) :: diagnostic
        type(resolved_src_t), allocatable :: out(:)
        integer :: n_out, n_unres, ierr

        call make_tmp('fo_test_worktree_git_dir', base)
        worktree = trim(base)//'/worktrees/app-wt'
        expected = trim(base)//'/worktrees/lib'
        call mkproj(worktree, '[dependencies]'//new_line('a')// &
            'lib = { path = "../lib" }')
        call fs_make_dir(trim(worktree)//'/.git')

        call resolve_with_diagnostic(worktree, out, n_out, n_unres, ierr, &
            diagnostic)
        call assert(ierr /= 0 .and. reports_missing_manifest(diagnostic, &
            expected), 'directory-style git metadata fails naming the direct path')
    end subroutine test_directory_git_keeps_direct_path

    subroutine write_git_pointer(worktree, primary)
        character(len=*), intent(in) :: worktree, primary
        character(len=128) :: worktree_name
        integer :: unit, slash

        slash = index(trim(worktree), '/', back=.true.)
        worktree_name = worktree(slash + 1:)
        call fs_make_dir(trim(primary)//'/.git/worktrees/'//trim(worktree_name))
        open (newunit=unit, file=trim(worktree)//'/.git', status='replace')
        write (unit, '(a)') 'gitdir: '//trim(primary)//'/.'// &
            'git/worktrees/'//trim(worktree_name)
        close (unit)
    end subroutine write_git_pointer

    subroutine test_dep_link_libs_propagate()
        !! fo compiles a dependency's C and C++ sources into the same archive as
        !! the project's, so the dependency's own `link` list has to reach the
        !! final link line. Without this a package that pulls in a C++ shim fails
        !! on __gxx_personality_v0 unless the consumer restates the whole list,
        !! which makes the dependency's manifest decorative.
        !!
        !! root names "m" and depends on "a"; a names "stdc++" and depends on
        !! transitive "b", which names "gmp" and "stdc++" again. The merged list
        !! must hold m, stdc++, gmp exactly once each, with the root's own entry
        !! still first. A dev-dep naming "dl" comes in too, because dev-dep
        !! sources are compiled into the test build.
        character(len=512) :: base, root, da, db, dv
        type(fpm_config_t), allocatable :: cfg
        integer :: ierr, i, n_stdcxx, n_gmp, n_dl
        logical :: has_m

        call make_tmp('fo_test_link_merge', base)
        root = trim(base)//'/root'
        da = trim(base)//'/a'
        db = trim(base)//'/b'
        dv = trim(base)//'/dev'
        call mkproj(root, '[build]'//new_line('a')//'link = ["m"]'// &
            new_line('a')//'[dependencies]'//new_line('a')// &
            'a = { path = "../a" }'//new_line('a')// &
            '[dev-dependencies]'//new_line('a')//'dev = { path = "../dev" }')
        call mkproj(da, '[build]'//new_line('a')//'link = ["stdc++"]'// &
            new_line('a')//'[dependencies]'//new_line('a')// &
            'b = { path = "../b" }')
        call mkproj(db, '[build]'//new_line('a')//'link = ["gmp", "stdc++"]')
        call mkproj(dv, '[build]'//new_line('a')//'link = ["dl"]')
        call fs_make_dir(trim(da)//'/src')
        call fs_make_dir(trim(db)//'/src')
        call fs_make_dir(trim(dv)//'/src')

        allocate (cfg)
        call fpm_config_parse(trim(root), cfg, ierr)
        call assert(ierr == 0, 'root manifest parses')
        call assert(cfg%n_link_libs == 1, 'root alone lists only its own lib')
        call merge_dep_link_libs(trim(root), cfg)

        has_m = trim(cfg%link_libs(1)) == 'm'
        n_stdcxx = 0
        n_gmp = 0
        n_dl = 0
        do i = 1, cfg%n_link_libs
            if (trim(cfg%link_libs(i)) == 'stdc++') n_stdcxx = n_stdcxx + 1
            if (trim(cfg%link_libs(i)) == 'gmp') n_gmp = n_gmp + 1
            if (trim(cfg%link_libs(i)) == 'dl') n_dl = n_dl + 1
        end do
        call assert(has_m, "root's own link entry stays first")
        call assert(n_stdcxx == 1, 'direct dep lib arrives, listed once')
        call assert(n_gmp == 1, 'transitive dep lib arrives')
        call assert(n_dl == 1, 'dev-dep lib arrives')
        call assert(cfg%n_link_libs == 4, 'no duplicates and nothing extra')
    end subroutine test_dep_link_libs_propagate

    subroutine resolve_with_diagnostic(project_dir, out, n_out, n_unres, &
            ierr, diagnostic)
        !! Run resolve_dep_srcs with fd 2 redirected to a scratch file, then
        !! return the text it wrote. An explicit error is then checked by the
        !! dependency it names, not only by its return code.
        character(len=*), intent(in) :: project_dir
        type(resolved_src_t), allocatable, intent(out) :: out(:)
        integer, intent(out) :: n_out, n_unres, ierr
        character(len=*), intent(out) :: diagnostic

        character(len=512) :: scratch
        character(len=1024) :: line
        integer(c_int) :: saved, captured, rc
        integer :: unit, ios

        call make_tmp('fo_test_dep_diag', scratch)
        diagnostic = ''
        saved = c_dup(2_c_int)
        captured = c_creat(trim(scratch)//c_null_char, 384_c_int)
        if (saved < 0_c_int .or. captured < 0_c_int) then
            diagnostic = 'stderr capture unavailable'
            call resolve_dep_srcs(project_dir, out, n_out, n_unres, ierr)
            return
        end if
        flush (error_unit)
        rc = c_dup2(captured, 2_c_int)
        rc = c_close(captured)
        call resolve_dep_srcs(project_dir, out, n_out, n_unres, ierr)
        flush (error_unit)
        rc = c_dup2(saved, 2_c_int)
        rc = c_close(saved)
        open (newunit=unit, file=trim(scratch), status='old', &
            action='read', iostat=ios)
        if (ios /= 0) return
        do
            read (unit, '(a)', iostat=ios) line
            if (ios /= 0) exit
            diagnostic = trim(diagnostic)//trim(line)//new_line('a')
        end do
        close (unit, status='delete')
    end subroutine resolve_with_diagnostic

    logical function reports_missing_manifest(diagnostic, dep_dir)
        !! True when the diagnostic names dep_dir/fpm.toml as missing.
        character(len=*), intent(in) :: diagnostic, dep_dir

        reports_missing_manifest = index(diagnostic, &
            'missing dependency manifest '//trim(dep_dir)//'/fpm.toml') > 0
    end function reports_missing_manifest

    subroutine mkproj(dir, deps_block)
        character(len=*), intent(in) :: dir, deps_block
        integer :: u

        call fs_make_dir(trim(dir))
        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "p"'
        if (len_trim(deps_block) > 0) write (u, '(a)') trim(deps_block)
        close (u)
    end subroutine mkproj

    subroutine make_tmp(prefix, path)
        !! Task-private fixture path under the scratch root from tmp_root.
        character(len=*), intent(in) :: prefix
        character(len=*), intent(out) :: path
        character(len=512) :: root
        integer :: count
        integer, save :: serial = 0

        serial = serial + 1
        call system_clock(count)
        call tmp_root(root)
        write (path, '(a,a,i0,a,i0,a,i0)') trim(root)//'/'//trim(prefix), &
            '-', process_getpid(), '-', count, '-', serial
    end subroutine make_tmp

    subroutine tmp_root(root)
        !! Scratch root chosen as fo_test_harness make_scratch does: $TMPDIR,
        !! or /var/tmp when unset or empty, with trailing slashes removed.
        character(len=*), intent(out) :: root

        integer :: n, ios

        root = ''
        call get_environment_variable('TMPDIR', root, status=ios)
        if (ios /= 0 .or. len_trim(root) == 0) root = '/var/tmp'
        n = len_trim(root)
        do while (n > 0)
            if (root(n:n) /= '/') exit
            n = n - 1
        end do
        root(n + 1:) = ''
    end subroutine tmp_root

end program test_dep_resolve
