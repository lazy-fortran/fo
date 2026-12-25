program test_source_limits
    !! Negative oracles: sources, units, flags and imports must neither be
    !! silently excluded nor silently truncated, and manifest tables fo does
    !! not read must be reported.
    use fo_scan, only: scan_unit_t, scan_dir_regex, MAX_PATH
    use fo_dag_bridge, only: build_dag_from_units
    use fx_dag, only: dag_t, MAX_NODES
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse
    use fo_lint, only: lint_finding_t, lint_file
    use fo_test_harness, only: make_scratch, join_path, write_text, remove_tree
    use fo_test_harness, only: assert_true, finish_assertions
    implicit none

    character(len=1), parameter :: nl = new_line('a')
    character(:), allocatable :: scratch

    call make_scratch('fo-source-limits', scratch)
    call test_fpm_source_scan_exclusions()
    call test_every_source_is_scanned()
    call test_overlong_source_path_fails()
    call test_dag_grows_past_initial_capacity()
    call test_manifest_tables()
    call test_long_manifest_lists()
    call test_use_only_symbol_limit()
    call remove_tree(scratch)
    call finish_assertions()

contains

    logical function listed(units, n, fragment)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n
        character(len=*), intent(in) :: fragment
        integer :: i

        listed = .false.
        do i = 1, n
            if (index(units(i)%filename, fragment) > 0) listed = .true.
        end do
    end function listed

    subroutine test_fpm_source_scan_exclusions()
        character(:), allocatable :: root
        type(scan_unit_t), allocatable :: units(:)
        integer :: n, ierr

        root = join_path(scratch, 'scan_policy')
        call write_text(join_path(root, 'fpm.toml'), 'name = "scan_policy"'//nl)
        call write_text(join_path(root, 'src/dependencies/dep.f90'), &
            'module in_dependencies'//nl//'end module in_dependencies'//nl)
        call write_text(join_path(root, 'src/venv/venv_mod.f90'), &
            'module in_venv'//nl//'end module in_venv'//nl)
        call write_text(join_path(root, 'src/node_modules/nm.f90'), &
            'module in_node_modules'//nl//'end module in_node_modules'//nl)
        call write_text(join_path(root, 'src/_deps/d.f90'), &
            'module in_underscore_deps'//nl//'end module in_underscore_deps'//nl)
        call write_text(join_path(root, 'build/skipped.f90'), &
            'module in_build'//nl//'end module in_build'//nl)
        call write_text(join_path(root, '.hidden/skipped.f90'), &
            'module in_hidden'//nl//'end module in_hidden'//nl)
        call write_text(join_path(root, 'src/tree/CMakeCache.txt'), nl)
        call write_text(join_path(root, 'src/tree/copy-pp.f90'), &
            'module copy'//nl//'end module copy'//nl)
        call scan_dir_regex(root, units, n, ierr)
        call assert_true(ierr == 0, 'policy scan succeeds')
        call assert_true(.not. listed(units, n, 'src/tree/copy-pp.f90'), &
            'a CMake build tree is excluded under any name')
        call assert_true(listed(units, n, 'src/dependencies/dep.f90'), &
            'FPM builds src/dependencies, so fo must scan it')
        call assert_true(listed(units, n, 'src/venv/venv_mod.f90'), &
            'src/venv is a source directory')
        call assert_true(listed(units, n, 'src/node_modules/nm.f90'), &
            'src/node_modules is a source directory')
        call assert_true(listed(units, n, 'src/_deps/d.f90'), &
            'src/_deps is a source directory')
        call assert_true(.not. listed(units, n, 'build/skipped.f90'), &
            'the project build directory is excluded')
        call assert_true(.not. listed(units, n, '.hidden/'), &
            'hidden directories are excluded')
    end subroutine test_fpm_source_scan_exclusions

    subroutine test_every_source_is_scanned()
        character(:), allocatable :: root
        character(len=32) :: name
        type(scan_unit_t), allocatable :: units(:)
        integer, parameter :: MANY = 8193
        integer :: i, n, ierr

        root = join_path(scratch, 'many')
        call write_text(join_path(root, 'fpm.toml'), 'name = "many"'//nl)
        do i = 1, MANY
            write (name, '(a,i0,a)') 'src/s', i, '.f90'
            call write_text(join_path(root, trim(name)), 'end'//nl)
        end do
        call scan_dir_regex(root, units, n, ierr)
        call assert_true(ierr == 0 .and. n == MANY, 'every one of 8193 sources is scanned')
        call remove_tree(root)
    end subroutine test_every_source_is_scanned

    subroutine test_overlong_source_path_fails()
        character(:), allocatable :: root, path
        type(scan_unit_t), allocatable :: units(:)
        integer :: i, n, ierr

        root = join_path(scratch, 'long')
        call write_text(join_path(root, 'fpm.toml'), 'name = "long"'//nl)
        path = join_path(root, 'src')
        do i = 1, 6
            path = join_path(path, repeat(char(96 + i), 100))
        end do
        call write_text(join_path(path, 'deep.f90'), &
            'module deep'//nl//'end module deep'//nl)
        call scan_dir_regex(root, units, n, ierr)
        call assert_true(ierr /= 0, 'a source path beyond the unit path length is an error')
    end subroutine test_overlong_source_path_fails

    subroutine test_dag_grows_past_initial_capacity()
        type(scan_unit_t), allocatable :: units(:)
        type(dag_t) :: dag
        character(len=24) :: name
        character(len=MAX_PATH), allocatable :: filenames(:)
        logical, allocatable :: is_test(:), is_prog(:)
        integer :: i, n, ierr

        n = MAX_NODES + 1
        allocate (units(n))
        do i = 1, n
            write (name, '(a,i0)') 'mod_', i
            units(i)%filename = trim(name)//'.f90'
            units(i)%module_name = name
            allocate (units(i)%deps(0))
        end do
        units(n)%is_test = .true.
        units(n)%is_program = .true.
        units(n)%program_name = 'last'
        call build_dag_from_units(units, n, dag, filenames, is_test, is_prog, ierr)
        call assert_true(ierr == 0 .and. dag%n_nodes == n + 1, &
            'units beyond the initial graph capacity are all kept')
        if (size(filenames) < n + 1 .or. size(is_test) < n + 1 .or. size(is_prog) < n + 1) then
            call assert_true(.false., 'the tables beside the graph hold every node')
            return
        end if
        call assert_true(all(filenames(n:n + 1) == units(n)%filename) .and. &
            filenames(1) == units(1)%filename .and. all(is_test(n:n + 1)) .and. &
            is_prog(n + 1) .and. .not. any(is_prog(:n)), &
            'the tables beside the graph hold every node')
    end subroutine test_dag_grows_past_initial_capacity

    subroutine parse_manifest(text, ierr, parsed)
        character(len=*), intent(in) :: text
        integer, intent(out) :: ierr
        type(fpm_config_t), intent(out), optional :: parsed
        type(fpm_config_t), allocatable :: config
        character(:), allocatable :: root

        root = join_path(scratch, 'manifest')
        call write_text(join_path(root, 'fpm.toml'), text)
        allocate (config)
        call fpm_config_parse(root, config, ierr)
        if (present(parsed)) parsed = config
    end subroutine parse_manifest

    subroutine test_manifest_tables()
        integer :: ierr

        call parse_manifest('name = "p"'//nl//'[extra.tool]'//nl//'x = 1'//nl// &
            '[install]'//nl//'library = true'//nl//'[profiles]'//nl, ierr)
        call assert_true(ierr == 0, 'tables accepted by fpm are accepted')
        call parse_manifest('name = "p"'//nl//'[librery]'//nl//'source-dir = "x"'//nl, &
            ierr)
        call assert_true(ierr /= 0, 'a misspelled table is an error')
        call parse_manifest('name = "p"'//nl//'[features]'//nl//'a.flags = "-O2"'//nl, &
            ierr)
        call assert_true(ierr == 0, 'a [features] table is accepted')
        call parse_manifest('name = "p"'//nl//'[features]'//nl//'a = 1'//nl, ierr)
        call assert_true(ierr /= 0, 'a feature without a property is an error')
        call parse_manifest('name = "p"'//nl//'[feature]'//nl//'a = 1'//nl, ierr)
        call assert_true(ierr /= 0, 'a misspelled feature table is an error')
        call test_dependency_subtables()
    end subroutine test_manifest_tables

    subroutine test_dependency_subtables()
        type(fpm_config_t) :: inline_form, table_form
        character(:), allocatable :: root
        integer :: ierr

        root = join_path(scratch, 'subtables')
        call write_text(join_path(root, 'fpm.toml'), 'name = "p"'//nl// &
            '[dependencies]'//nl// &
            'bar = { git = "https://example.invalid/bar.git", tag = "v1" }'//nl// &
            '[dev-dependencies]'//nl//'loc = { path = "../loc" }'//nl)
        call fpm_config_parse(root, inline_form, ierr)
        call assert_true(ierr == 0, 'inline dependencies parse')
        call write_text(join_path(root, 'fpm.toml'), 'name = "p"'//nl// &
            '[dependencies.bar]'//nl// &
            'git = "https://example.invalid/bar.git"'//nl//'tag = "v1"'//nl// &
            '[dev-dependencies.loc]'//nl//'path = "../loc"'//nl)
        call fpm_config_parse(root, table_form, ierr)
        call assert_true(ierr == 0, 'dependency tables parse')
        call assert_true(table_form%n_deps == 1 .and. inline_form%n_deps == 1, &
            'one dependency in each spelling')
        call assert_true(table_form%n_dev_deps == 1 .and. inline_form%n_dev_deps == 1, &
            'one dev dependency in each spelling')
        if (table_form%n_deps == 1 .and. inline_form%n_deps == 1) then
            call assert_true(trim(table_form%deps(1)%name) == trim(inline_form%deps(1)%name) &
                .and. trim(table_form%deps(1)%git) == trim(inline_form%deps(1)%git) &
                .and. trim(table_form%deps(1)%tag) == trim(inline_form%deps(1)%tag) &
                .and. trim(table_form%deps(1)%git) == 'https://example.invalid/bar.git', &
                'table and inline spellings give the same git dependency')
        end if
        if (table_form%n_dev_deps == 1 .and. inline_form%n_dev_deps == 1) then
            call assert_true(trim(table_form%dev_deps(1)%name) == 'loc' &
                .and. trim(table_form%dev_deps(1)%path) == &
                trim(inline_form%dev_deps(1)%path), 'same dev path dependency')
        end if
    end subroutine test_dependency_subtables

    subroutine test_long_manifest_lists()
        type(fpm_config_t), allocatable :: config
        character(:), allocatable :: flags, libs
        character(len=24) :: item
        integer :: i, ierr

        flags = ''
        libs = ''
        do i = 1, 70
            write (item, '(a,i0,a)') '"-DF', i, '", '
            flags = flags//trim(item)
            write (item, '(a,i0,a)') '"lib', i, '", '
            libs = libs//trim(item)
        end do
        allocate (config)
        call parse_manifest('name = "p"'//nl//'[fortran]'//nl//'[build]'//nl// &
            'link = ['//libs//'"last"]'//nl, ierr, config)
        call assert_true(ierr == 0 .and. config%n_link_libs == 71, &
            'all 71 link libraries are kept')
        if (config%n_link_libs == 71) call assert_true( &
            trim(config%link_libs(71)) == 'last', 'the last link library is kept')
        call parse_manifest('name = "p"'//nl//'[preprocess.cpp]'//nl// &
            'macros = ['//flags//'"LAST"]'//nl, ierr)
        call assert_true(ierr == 0, '71 macros are accepted')
        call parse_manifest('name = "p"'//nl//'[build]'//nl//'link = ['//nl// &
            repeat('    "libx",'//nl, 300)//'"last"]'//nl, ierr, config)
        call assert_true(ierr == 0 .and. config%n_link_libs > 0, &
            'an array over 300 lines is read')
        if (config%n_link_libs > 0) call assert_true( &
            trim(config%link_libs(config%n_link_libs)) == 'last', &
            'the end of a long array is read')
    end subroutine test_long_manifest_lists

    subroutine test_use_only_symbol_limit()
        character(:), allocatable :: path, text
        character(len=24) :: item
        type(lint_finding_t), allocatable :: findings(:)
        integer :: i, j, n

        text = 'program m'//nl
        do j = 1, 6
            write (item, '(i0)') j
            text = text//'use other'//trim(item)//', only: '
            do i = 1, 100
                write (item, '(a,i0,a,i0)') 's', j, '_', i
                if (i > 1) text = text//', '
                text = text//trim(item)
            end do
            text = text//nl
        end do
        text = text//'implicit none'//nl//'end program m'//nl
        path = join_path(scratch, 'many_symbols.f90')
        call write_text(path, text)
        n = 0
        call lint_file(path, findings, n)
        call assert_true(n == 600, 'all 600 unused symbols of six long use lists are reported')
    end subroutine test_use_only_symbol_limit

end program test_source_limits
