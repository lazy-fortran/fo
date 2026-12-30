program test_fpm_config
    use, intrinsic :: iso_fortran_env, only: output_unit
    use fo_fpm_config, only: fpm_config_t, fpm_config_parse, fpm_config_init, &
        fpm_config_allocate, &
        manifest_test_args, manifest_test_name, fpm_feature_select, &
        fpm_profile_flags_replaced, fpm_profile_known
    use fo_util, only: make_tmpfile, temporary_root
    use fo_test_harness, only: make_scratch, write_text, remove_tree, run_list, argv
    use fo_fs, only: fs_make_dir, fs_remove_tree
    implicit none

    integer :: n_pass, n_fail

    n_pass = 0
    n_fail = 0

    call test_parse_fo_own_toml()
    call test_toml_literal_strings()
    call test_many_fo_inputs()
    call test_init_defaults()
    call test_reparse_resets_defaults()
    call test_parse_missing_file()
    call test_dotted_dependency_keys()
    call test_registry_dependency_fields()
    call test_long_manifest_tables()
    call test_dependency_source_conflicts()
    call test_blas_metapackage()
    call test_source_metapackages()
    call test_system_metapackages()
    call test_flags_with_equals_inline('[build]')
    call test_flags_with_equals_inline('[extra.fo]')
    call test_flags_multiline_array()
    call test_preprocess_macros()
    call test_features_and_profiles()
    call test_per_test_arguments()
    call test_long_test_name()
    call test_unbounded_arrays()
    call test_external_modules_array()
    call test_implicit_typing_allowed()

    write (output_unit, '(a,i0,a,i0,a)') 'fpm_config: ', n_pass, ' pass, ', n_fail, ' fail'
    if (n_fail > 0) stop 1

contains

    subroutine test_toml_literal_strings()
        type(fpm_config_t) :: c
        character(:), allocatable :: directory
        character(len=*), parameter :: nl = new_line('a')
        character(len=*), parameter :: windows_path = &
            'C:'//achar(92)//'Fortran "SDK"'//achar(92)//'part#1'//achar(92)
        integer :: ierr

        call make_scratch('fo-toml-literal', directory)
        call write_text(directory//'/fpm.toml', &
            "name = 'native_link_consumer' # outside comment"//nl// &
            "version = '0.1.0'"//nl// &
            '[dependencies]'//nl// &
            "windows_path = { path = '"//windows_path//"' } # outside comment"//nl// &
            "literal_path = { path = '/tmp/Fortran # data' }"//nl// &
            '[[executable]]'//nl// &
            "name = 'numerical#oracle' # outside comment"//nl// &
            "source-dir = 'app'"//nl//"main = 'main.f90'"//nl// &
            '[extra.fo]'//nl//"dispatcher = '' # an empty literal"//nl)
        call fpm_config_parse(directory, c, ierr)
        call assert(ierr == 0, 'literal strings: manifest parses')
        call assert(trim(c%name) == 'native_link_consumer', &
            'literal strings: public consumer name excludes delimiters')
        call assert(trim(c%version) == '0.1.0', 'literal strings: version text')
        call assert(c%n_deps == 2, 'literal strings: both declared paths survive')
        if (c%n_deps == 2) then
            call assert(trim(c%deps(1)%path) == windows_path, &
                'literal strings: backslashes, double quotes and hash stay literal')
            call assert(trim(c%deps(2)%path) == '/tmp/Fortran # data', &
                'literal strings: POSIX path preserves its quoted hash')
        end if
        call assert(c%n_exes == 1, 'literal strings: executable recorded')
        if (c%n_exes == 1) call assert(trim(c%exes(1)%name) == 'numerical#oracle', &
            'literal strings: executable name preserves its quoted hash')
        call assert(len_trim(c%dispatcher) == 0, &
            'literal strings: empty value has no delimiter characters')

        call write_text(directory//'/fpm.toml', &
            'name = "basic''#oracle" # outside comment'//nl// &
            'version = "0.1.0"'//nl)
        call fpm_config_parse(directory, c, ierr)
        call assert(ierr == 0, 'basic strings: existing quote form still parses')
        call assert(trim(c%name) == "basic'#oracle", &
            'basic strings: apostrophe does not expose a quoted hash as comment')
        call remove_tree(directory)
    end subroutine test_toml_literal_strings

    subroutine assert(cond, msg)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: msg

        if (cond) then
            n_pass = n_pass + 1
        else
            n_fail = n_fail + 1
            write (output_unit, '(a,a)') 'FAIL: ', msg
        end if
    end subroutine assert

    subroutine test_init_defaults()
        type(fpm_config_t) :: c

        call fpm_config_init(c)
        call assert(trim(c%source_dir) == 'src', 'default source_dir = src')
        call assert(trim(c%app_dir) == 'app', 'default app_dir = app')
        call assert(trim(c%test_dir) == 'test', 'default test_dir = test')
        call assert(c%auto_executables, 'default auto_executables = true')
        call assert(c%auto_tests, 'default auto_tests = true')
        call assert(c%auto_examples, 'default auto_examples = true')
        call assert(c%n_deps == 0, 'default n_deps = 0')
        call assert(c%n_dev_deps == 0, 'default n_dev_deps = 0')
    end subroutine test_init_defaults

    subroutine test_reparse_resets_defaults()
        type(fpm_config_t) :: c
        character(len=512) :: dir
        integer :: ierr, u, ios, status

        call make_tmpfile('fo-fpm-config-reparse', dir)
        call fs_make_dir(trim(dir), status)
        if (status /= 0) then
            call assert(.false., 'reparse: fixture directory created')
            return
        end if
        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'reparse: nondefault manifest created')
            call fs_remove_tree(trim(dir), status)
            return
        end if
        write (u, '(a)') 'name = "reused-config"'
        write (u, '(a)') 'version = "1.2.3"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'dep = { git = "https://example.invalid/dep", '// &
            'rev = "0123456789abcdef" }'
        write (u, '(a)') '[[test]]'
        write (u, '(a)') 'name = "special"'
        write (u, '(a)') 'main = "special.f90"'
        write (u, '(a)') '[extra.fo]'
        write (u, '(a)') 'test-timeout = 17'
        write (u, '(a)') 'debug-info = "full"'
        write (u, '(a)') 'pic = true'
        write (u, '(a)') 'link = "shared"'
        write (u, '(a)') 'dispatcher = "suite"'
        write (u, '(a)') '[extra.fo.test-args]'
        write (u, '(a)') 'special = ["--flag"]'
        write (u, '(a)') '[[extra.fo.inputs]]'
        write (u, '(a)') 'path = "fixture.dat"'
        write (u, '(a)') 'role = "test-fixture"'
        close (u)

        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr == 0, 'reparse: nondefault manifest parses')
        call assert(c%n_deps == 1, 'reparse: dependency recorded')
        if (c%n_deps == 1) then
            call assert(allocated(c%deps(1)%rev), &
                'reparse: dependency revision allocated')
        end if
        call assert(c%n_tests == 1, 'reparse: named test recorded')
        call assert(c%n_test_arg_sets == 1, 'reparse: test arguments recorded')
        call assert(c%n_fo_inputs == 1, 'reparse: input declaration recorded')
        call assert(c%test_timeout == 17, 'reparse: nondefault timeout recorded')
        call assert(c%pic .and. c%link_shared, &
            'reparse: nondefault build settings recorded')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'reparse: minimal manifest opened')
            call fs_remove_tree(trim(dir))
            return
        end if
        write (u, '(a)') 'name = "fresh-config"'
        close (u)
        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr == 0, 'reparse: minimal manifest parses')
        call assert(trim(c%name) == 'fresh-config', &
            'reparse: new name replaces prior name')
        call assert(trim(c%version) == '', 'reparse: version resets')
        call assert(trim(c%source_dir) == 'src', 'reparse: source dir default')
        call assert(c%n_deps == 0 .and. c%n_tests == 0 .and. &
            c%n_test_arg_sets == 0 .and. c%n_fo_inputs == 0, &
            'reparse: prior declarations are cleared')
        call assert(c%test_timeout == 0 .and. trim(c%debug_info) == '' .and. &
            .not. c%pic .and. .not. c%link_shared .and. &
            trim(c%dispatcher) == '', 'reparse: extra settings reset')
        call assert(.not. allocated(c%deps(1)%rev), &
            'reparse: dependency revision deallocated')
        call assert(.not. allocated(c%test_arg_sets(1)%args), &
            'reparse: test args deallocated')
        call fs_remove_tree(trim(dir))
    end subroutine test_reparse_resets_defaults

    subroutine test_parse_missing_file()
        type(fpm_config_t) :: c
        integer :: ierr

        call fpm_config_parse('/nonexistent/path', c, ierr)
        call assert(ierr /= 0, 'missing file returns error')
    end subroutine test_parse_missing_file

    subroutine test_parse_fo_own_toml()
        type(fpm_config_t) :: c
        integer :: ierr
        character(len=256) :: fo_dir

        ! fo runs every test binary with the project root as its working
        ! directory, so fo's own fpm.toml is always at './fpm.toml' here
        ! regardless of where fo itself was invoked from.
        fo_dir = '.'
        call fpm_config_parse(fo_dir, c, ierr)

        call assert(ierr == 0, 'parse fo fpm.toml succeeds')
        if (ierr /= 0) return

        call assert(trim(c%name) == 'fo', 'name = fo')
        call assert(len_trim(c%version) > 0, 'version not empty')
        call assert(trim(c%source_dir) == 'src', 'source_dir = src')
        call assert(trim(c%app_dir) == 'app', 'app_dir = app')
        call assert(trim(c%test_dir) == 'test', 'test_dir = test')
        call assert(c%n_deps >= 1, 'at least 1 dep (fortsched)')

        block
            integer :: i
            logical :: found_fx

            found_fx = .false.
            do i = 1, c%n_deps
                if (trim(c%deps(i)%name) == 'fortsched') found_fx = .true.
            end do
            call assert(found_fx, 'dep fortsched present')
        end block
    end subroutine test_parse_fo_own_toml

    subroutine test_many_fo_inputs()
        integer, parameter :: input_count = 152
        type(fpm_config_t) :: c
        integer :: ierr, u, ios, i, attempt, clock_count, exitstat
        character(len=64) :: suffix
        character(len=:), allocatable :: dir
        logical :: created

        created = .false.
        do attempt = 1, 64
            call system_clock(clock_count)
            write (suffix, '(i0,a,i0)') clock_count, '_', attempt
            dir = temporary_root()//'/fo_test_many_inputs_'//trim(suffix)
            call fs_make_dir(trim(dir), exitstat)
            if (exitstat == 0) then
                created = .true.
                exit
            end if
        end do
        if (.not. created) then
            call assert(.false., 'many_fo_inputs: cannot create temp dir')
            return
        end if
        open (newunit=u, file=dir//'/fpm.toml', status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'many_fo_inputs: cannot write fpm.toml')
            call fs_remove_tree(dir)
            return
        end if
        write (u, '(a)') 'name = "many-fo-inputs"'
        do i = 1, input_count
            write (u, '(a)') '[[extra.fo.inputs]]'
            write (u, '(a,i0,a)') 'path = "input-', i, '.dat"'
            write (u, '(a)') 'role = "test-fixture"'
        end do
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'many_fo_inputs: 152 declarations parse')
        if (ierr == 0) then
            call assert(c%n_fo_inputs == input_count, &
                'many_fo_inputs: all declarations retained')
            call assert(trim(c%fo_inputs(input_count)%path) == &
                'input-152.dat', 'many_fo_inputs: last declaration retained')
        end if
        call fs_remove_tree(dir)
    end subroutine test_many_fo_inputs

    subroutine test_dotted_dependency_keys()
        type(fpm_config_t) :: c
        integer :: ierr, u, ios
        character(len=*), parameter :: dir = '/tmp/fo_test_dotted_deps'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'dotted_dependency_keys: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "dotted-dependencies"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'toml-f.git = "https://example.invalid/toml-f"'
        write (u, '(a)') 'toml-f.rev = "0123456789abcdef"'
        write (u, '(a)') 'fortran-shlex.git = "https://example.invalid/shlex"'
        write (u, '(a)') 'fortran-shlex.tag = "2.0.1"'
        write (u, '(a)') 'inline = { git = "https://example.invalid/inline", '// &
            'rev = "fedcba9876543210" }'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'dotted_dependency_keys: parse succeeds')
        call assert(c%n_deps == 3, 'dotted_dependency_keys: three dependencies')
        if (c%n_deps >= 3) then
            call assert(trim(c%deps(1)%name) == 'toml-f', &
                'dotted_dependency_keys: first name')
            call assert(len_trim(c%deps(1)%git) > 0, &
                'dotted_dependency_keys: first git source')
            call assert(allocated(c%deps(1)%rev), &
                'dotted_dependency_keys: revision allocated')
            call assert(trim(c%deps(1)%rev) == '0123456789abcdef', &
                'dotted_dependency_keys: exact revision')
            call assert(trim(c%deps(2)%name) == 'fortran-shlex', &
                'dotted_dependency_keys: second name')
            call assert(trim(c%deps(2)%tag) == '2.0.1', &
                'dotted_dependency_keys: second tag')
            call assert(allocated(c%deps(3)%rev), &
                'dotted_dependency_keys: inline revision allocated')
            call assert(trim(c%deps(3)%rev) == 'fedcba9876543210', &
                'dotted_dependency_keys: inline revision')
        end if
        call fs_remove_tree(dir)
    end subroutine test_dotted_dependency_keys

    subroutine test_long_manifest_tables()
        type(fpm_config_t), allocatable :: config
        character(len=512) :: dir
        character(len=32) :: number
        character(len=16), parameter :: sections(3) = &
            [character(len=16) :: 'executable', 'test', 'example']
        integer :: kind, count, i, unit, ierr, status

        call fpm_config_allocate(config)
        call make_tmpfile('fo-manifest-capacity', dir)
        call fs_make_dir(trim(dir), status)
        call assert(status == 0, 'manifest capacity fixture created')
        if (status /= 0) return
        do kind = 1, 3
            do count = 64, 200, 68
                open (newunit=unit, file=trim(dir)//'/fpm.toml', status='replace')
                write (unit, '(a)') 'name = "capacity"'
                do i = 1, count
                    write (number, '(i0)') i
                    write (unit, '(a)') '[['//trim(sections(kind))//']]'
                    write (unit, '(a)') 'name = "entry_'//trim(number)//'"'
                end do
                close (unit)
                call fpm_config_parse(trim(dir), config, ierr)
                call assert(ierr == 0, trim(sections(kind))// &
                    ': declarations beyond 64 are supported')
                write (number, '(i0)') count
                select case (kind)
                case (1)
                    call assert(config%n_exes == count, 'all executables retained')
                    call assert(trim(config%exes(count)%name) == &
                        'entry_'//trim(number), 'last executable keeps its name')
                case (2)
                    call assert(config%n_tests == count, 'all tests retained')
                    call assert(trim(config%tests(count)%name) == &
                        'entry_'//trim(number), 'last test keeps its name')
                case (3)
                    call assert(config%n_examples == count, 'all examples retained')
                    call assert(trim(config%examples(count)%name) == &
                        'entry_'//trim(number), 'last example keeps its name')
                end select
            end do
        end do
        do count = 128, 129
            open (newunit=unit, file=trim(dir)//'/fpm.toml', status='replace')
            write (unit, '(a)') 'name = "capacity"'
            write (unit, '(a)') '[extra.fo.test-args]'
            do i = 1, count
                write (number, '(i0)') i
                write (unit, '(a)') 'entry_'//trim(number)//' = ["argument"]'
            end do
            close (unit)
            call fpm_config_parse(trim(dir), config, ierr)
            call assert(ierr == 0 .and. config%n_test_arg_sets == count, &
                'all test argument sets are kept')
            call assert(trim(config%test_arg_sets(count)%name) == &
                'entry_'//trim(number), 'last test argument set keeps its name')
        end do
        do kind = 1, 2
            do count = 0, 1
                open (newunit=unit, file=trim(dir)//'/fpm.toml', status='replace')
                write (unit, '(a)') 'name = "capacity"'
                if (kind == 1) then
                    write (unit, '(a)') '[dependencies]'
                else
                    write (unit, '(a)') '[dev-dependencies]'
                end if
                do i = 1, 64/kind + count
                    write (number, '(i0)') i
                    write (unit, '(a)') 'dep_'//trim(number)//' = { path = "unused" }'
                end do
                close (unit)
                call fpm_config_parse(trim(dir), config, ierr)
                call assert(ierr == 0, 'a long dependency table is accepted')
                if (kind == 1) then
                    call assert(config%n_deps == 64 + count, 'all dependencies are kept')
                    call assert(trim(config%deps(64 + count)%name) == &
                        'dep_'//trim(number), 'last dependency keeps its name')
                else
                    call assert(config%n_dev_deps == 32 + count, &
                        'all dev dependencies are kept')
                    call assert(trim(config%dev_deps(32 + count)%name) == &
                        'dep_'//trim(number), 'last dev dependency keeps its name')
                end if
            end do
        end do
        do count = 256, 257
            open (newunit=unit, file=trim(dir)//'/fpm.toml', status='replace')
            write (unit, '(a)') 'name = "capacity"'
            do i = 1, count
                write (number, '(i0)') i
                write (unit, '(a)') '[[extra.fo.inputs]]'
                write (unit, '(a)') 'path = "fixture_'//trim(number)//'"'
                write (unit, '(a)') 'role = "test-fixture"'
            end do
            close (unit)
            call fpm_config_parse(trim(dir), config, ierr)
            call assert(ierr == 0 .and. config%n_fo_inputs == count, &
                'all declared fixture inputs are kept')
            call assert(trim(config%fo_inputs(count)%path) == &
                'fixture_'//trim(number), 'last fixture input keeps its path')
        end do
        call fs_remove_tree(trim(dir), status)
        call assert(status == 0, 'manifest capacity fixture removed')
    end subroutine test_long_manifest_tables

    subroutine test_registry_dependency_fields()
        type(fpm_config_t) :: c
        character(len=512) :: dir
        integer :: ierr, u, ios, status

        call make_tmpfile('fo-registry-fields', dir)
        call fs_make_dir(trim(dir), status)
        call assert(status == 0, 'registry_fields: fixture directory created')
        if (status /= 0) return

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'registry_fields: manifest created')
            return
        end if
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'pinned.namespace = "demo"'
        write (u, '(a)') 'pinned.v = "1.2.3"'
        write (u, '(a)') 'latest.namespace = "demo"'
        write (u, '(a)') 'inline = { namespace = "other", v = "2.1" }'
        close (u)

        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr == 0, 'registry_fields: valid registry entries parse')
        if (ierr == 0) then
            call assert(c%n_deps == 3, 'registry_fields: three deps retained')
            call assert(trim(c%deps(1)%namespace) == 'demo' .and. &
                c%deps(1)%namespace_seen, 'registry_fields: dotted namespace')
            call assert(trim(c%deps(1)%registry_v) == '1.2.3' .and. &
                c%deps(1)%registry_v_seen, 'registry_fields: dotted exact v')
            call assert(trim(c%deps(2)%namespace) == 'demo' .and. &
                .not. c%deps(2)%registry_v_seen, &
                'registry_fields: absent v remains distinct from explicit v')
            call assert(trim(c%deps(3)%namespace) == 'other' .and. &
                trim(c%deps(3)%registry_v) == '2.1' .and. &
                c%deps(3)%registry_v_seen, 'registry_fields: inline namespace/v')
        end if

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "reset_registry"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'local = { path = "dependency" }'
        close (u)
        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr == 0, 'registry_fields: reparse a path dependency')
        call assert(.not. c%deps(1)%namespace_seen .and. &
            .not. c%deps(1)%registry_v_seen, 'registry_fields: selection flags reset')
        call assert(trim(c%deps(1)%namespace) == '' .and. &
            trim(c%deps(1)%registry_v) == '', &
            'registry_fields: selection strings reset')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'wildcard.namespace = "demo"'
        write (u, '(a)') 'wildcard.v = "*"'
        close (u)
        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr /= 0, 'registry_fields: wildcard v rejected')
        call assert(index(c%dependency_parse_error, 'invalid registry v') > 0, &
            'registry_fields: wildcard diagnostic identifies invalid v')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') &
            'path_and_v = { path = "../dep", v = "1.0.0" }'
        close (u)
        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr /= 0, 'registry_fields: v with path rejected')
        call assert(index(c%dependency_parse_error, 'v with path or git') > 0, &
            'registry_fields: path/v diagnostic identifies conflict')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace', &
            iostat=ios)
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') &
            'git_and_v = { git = "https://example.invalid/dep", v = "1.0" }'
        close (u)
        call fpm_config_parse(trim(dir), c, ierr)
        call assert(ierr /= 0, 'registry_fields: v with git rejected')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='old', iostat=ios)
        if (ios == 0) close (u, status='delete')
        call fs_remove_tree(trim(dir), status)
        call assert(status == 0, 'registry_fields: fixture cleaned')
    end subroutine test_registry_dependency_fields

    subroutine test_dependency_source_conflicts()
        type(fpm_config_t) :: c
        character(len=512) :: dir
        character(len=160), parameter :: entries(6) = [character(len=160) :: &
            'dep = { path = ".", git = "https://example.invalid/dep" }', &
            'dep = { git = "https://example.invalid/dep", '// &
            'branch = "main", tag = "v1" }', &
            'dep.branch = "main"', &
            'dep = { path = "", git = "https://example.invalid/dep" }', &
            'dep = { path = "." }', &
            'dep = { git = "https://example.invalid/dep", tag = "v1" }' ]
        character(len=32), parameter :: sections(6) = [character(len=32) :: &
            '[dependencies]', '[dependencies]', '[dev-dependencies]', &
            '[dependencies]', '[dependencies]', '[dependencies]' ]
        character(len=80), parameter :: expected(4) = [character(len=80) :: &
            'both path and git', 'only one of branch, tag, or rev', &
            'Git selector without git', 'both path and git' ]
        integer :: i, u, ios, status

        call make_tmpfile('fo-dep-source-conflicts', dir)
        call fs_make_dir(trim(dir), status)
        if (status /= 0) then
            call assert(.false., 'dependency conflict fixture directory created')
            return
        end if
        do i = 1, size(entries)
            open (newunit=u, file=trim(dir)//'/fpm.toml', &
                status='replace', iostat=ios)
            if (ios /= 0) then
                call assert(.false., 'dependency conflict manifest created')
                exit
            end if
            write (u, '(a)') 'name = "dependency-source-fixture"'
            write (u, '(a)') trim(sections(i))
            write (u, '(a)') trim(entries(i))
            close (u)
            call fpm_config_parse(trim(dir), c, status)
            if (i <= size(expected)) then
                call assert(status /= 0, 'conflicting dependency rejected')
                call assert(index(c%dependency_parse_error, trim(expected(i))) > 0, &
                    'conflict diagnostic identifies the cause')
                call assert(index(c%dependency_parse_error, 'dep') > 0, &
                    'conflict diagnostic names the dependency')
            else
                call assert(status == 0, 'valid dependency source accepted')
            end if
        end do
        open (newunit=u, file=trim(dir)//'/fpm.toml', status='old', iostat=ios)
        if (ios == 0) close (u, status='delete')
        call fs_remove_tree(trim(dir), status)
        call assert(status == 0, 'dependency conflict fixture cleaned')
    end subroutine test_dependency_source_conflicts

    subroutine test_blas_metapackage()
        !! The oracle is the provider contract: when pkg-config has a BLAS
        !! provider, fo must import at least one provider flag; when none is
        !! installed, the metapackage must fail instead of silently guessing.
        type(fpm_config_t) :: c
        integer :: ierr, u, ios, exitstat, i
        logical :: provider_available
        character(len=*), parameter :: candidates(4) = [ character(len=32) :: &
            'mkl-dynamic-lp64-tbb', 'openblas', 'blas', 'flexiblas' ]
        character(len=*), parameter :: dir = '/tmp/fo_test_blas_meta'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'blas_metapackage: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "blas-metapackage"'
        write (u, '(a)') 'dependencies.blas = "*"'
        close (u)

        provider_available = .false.
        do i = 1, size(candidates)
            call run_list(argv('pkg-config', '--exists', &
                trim(candidates(i))), exitstat)
            if (exitstat == 0) provider_available = .true.
        end do

        call fpm_config_parse(dir, c, ierr)
        call assert(c%blas, 'blas_metapackage: request is recorded')
        call assert((ierr == 0) .eqv. provider_available, &
            'blas_metapackage: provider availability controls resolution')
        if (ierr == 0) then
            call assert(c%n_link_libs > 0 .or. c%n_flags > 0, &
                'blas_metapackage: provider flags are imported')
        end if
        call fs_remove_tree(dir)
    end subroutine test_blas_metapackage

    subroutine test_source_metapackages()
        !! stdlib and minpack are fpm metapackages backed by pinned git
        !! dependencies.  The oracle is the dependency contract, not a copy of
        !! fo's parser: both source names and the stdlib test dependency must be
        !! present after resolution.
        type(fpm_config_t) :: c
        integer :: ierr, u, ios
        character(len=*), parameter :: dir = '/tmp/fo_test_source_meta'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'source_metapackages: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "source-metapackages"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'stdlib = "*"'
        write (u, '(a)') 'minpack = "*"'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'source_metapackages: resolution succeeds')
        call assert(c%stdlib .and. c%minpack, &
            'source_metapackages: requests are recorded')
        call assert(has_dependency(c, 'stdlib'), &
            'source_metapackages: stdlib source dependency is added')
        call assert(has_dependency(c, 'minpack'), &
            'source_metapackages: minpack source dependency is added')
        call assert(has_dev_dependency(c, 'test-drive'), &
            'source_metapackages: test-drive dev dependency is added')
        call assert(dev_dependency_tag(c, 'test-drive') == 'v0.4.0', &
            'source_metapackages: test-drive is pinned by tag, not by branch')
        call fs_remove_tree(dir)
    end subroutine test_source_metapackages

    subroutine test_system_metapackages()
        !! hdf5, netcdf, and mpi are resolved from the local system.  The
        !! independent oracle asks the provider tools whether each package is
        !! available, then checks that fo agrees and imports usable metadata.
        type(fpm_config_t) :: c
        integer :: ierr, u, ios, exitstat
        logical :: available
        character(len=*), parameter :: dir = '/tmp/fo_test_system_meta'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'system_metapackages: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "system-metapackages"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'hdf5 = "*"'
        write (u, '(a)') 'netcdf = "*"'
        write (u, '(a)') 'mpi = "*"'
        close (u)

        available = .true.
        call run_list(argv('pkg-config', '--exists', 'hdf5'), exitstat)
        available = available .and. exitstat == 0
        call run_list(argv('pkg-config', '--exists', 'netcdf'), exitstat)
        available = available .and. exitstat == 0
        call run_list(argv('pkg-config', '--exists', 'netcdf-fortran'), exitstat)
        available = available .and. exitstat == 0
        call run_list(argv('mpifort', '--version'), exitstat)
        available = available .and. exitstat == 0

        call fpm_config_parse(dir, c, ierr)
        call assert((ierr == 0) .eqv. available, &
            'system_metapackages: provider availability controls resolution')
        if (ierr == 0) then
            call assert(c%hdf5 .and. c%netcdf .and. c%mpi, &
                'system_metapackages: requests are recorded')
            call assert(c%n_link_libs > 0 .and. c%n_flags > 0, &
                'system_metapackages: provider flags are imported')
            call assert(c%n_external_modules > 0, &
                'system_metapackages: external modules are recorded')
        end if
        call fs_remove_tree(dir)
    end subroutine test_system_metapackages

    logical function has_dependency(c, name)
        type(fpm_config_t), intent(in) :: c
        character(len=*), intent(in) :: name
        integer :: i

        has_dependency = .false.
        do i = 1, c%n_deps
            if (trim(c%deps(i)%name) == trim(name)) then
                has_dependency = .true.
                return
            end if
        end do
    end function has_dependency

    logical function has_dev_dependency(c, name)
        type(fpm_config_t), intent(in) :: c
        character(len=*), intent(in) :: name
        integer :: i

        has_dev_dependency = .false.
        do i = 1, c%n_dev_deps
            if (trim(c%dev_deps(i)%name) == trim(name)) then
                has_dev_dependency = .true.
                return
            end if
        end do
    end function has_dev_dependency

    function dev_dependency_tag(c, name) result(tag)
        type(fpm_config_t), intent(in) :: c
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: tag
        integer :: i

        tag = '<missing>'
        do i = 1, c%n_dev_deps
            if (trim(c%dev_deps(i)%name) == trim(name)) then
                if (len_trim(c%dev_deps(i)%branch) > 0) then
                    tag = '<branch>'
                else
                    tag = trim(c%dev_deps(i)%tag)
                end if
            end if
        end do
    end function dev_dependency_tag

    subroutine test_flags_with_equals_inline(table)
        !! Flags with '=' (e.g. -fsanitize=address) must be preserved verbatim
        !! when written as a single-line TOML array in [build] or [extra.fo] flags.
        character(len=*), intent(in) :: table
        type(fpm_config_t) :: c
        integer :: ierr, u, ios
        character(len=256) :: dir
        character(len=512) :: toml_path

        dir = '/tmp/fo_test_flags_eq'
        call fs_make_dir(trim(dir))
        toml_path = trim(dir)//'/fpm.toml'
        open (newunit=u, file=trim(toml_path), status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'flags_with_equals_inline: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "test"'
        write (u, '(a)') 'version = "0.1.0"'
        write (u, '(a)') ''
        write (u, '(a)') table
        write (u, '(a)') 'flags = ["-O0", "-fsanitize=address"]'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'flags_with_equals_inline: parse succeeds')
        call assert(c%n_flags == 2, 'flags_with_equals_inline: 2 flags')
        if (c%n_flags >= 1) &
            call assert(trim(c%flags(1)) == '-O0', 'flags_with_equals_inline: first flag = -O0')
        if (c%n_flags >= 2) &
            call assert(trim(c%flags(2)) == '-fsanitize=address', &
            'flags_with_equals_inline: second flag = -fsanitize=address')
        call fs_remove_tree(trim(dir))
    end subroutine test_flags_with_equals_inline

    subroutine test_flags_multiline_array()
        !! Flags in a multi-line TOML array must all be captured, including
        !! flags containing '='.
        type(fpm_config_t) :: c
        integer :: ierr, u, ios
        character(len=256) :: dir
        character(len=512) :: toml_path

        dir = '/tmp/fo_test_flags_ml'
        call fs_make_dir(trim(dir))
        toml_path = trim(dir)//'/fpm.toml'
        open (newunit=u, file=trim(toml_path), status='replace', iostat=ios)
        if (ios /= 0) then
            call assert(.false., 'flags_multiline_array: cannot write fpm.toml')
            return
        end if
        write (u, '(a)') 'name = "test2"'
        write (u, '(a)') 'version = "0.1.0"'
        write (u, '(a)') ''
        write (u, '(a)') '[build]'
        write (u, '(a)') 'flags = ['
        write (u, '(a)') '  "-g",'
        write (u, '(a)') '  "-O0",'
        write (u, '(a)') '  "-fsanitize=address"'
        write (u, '(a)') ']'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'flags_multiline_array: parse succeeds')
        call assert(c%n_flags == 3, 'flags_multiline_array: 3 flags')
        if (c%n_flags >= 1) &
            call assert(trim(c%flags(1)) == '-g', 'flags_multiline_array: first flag = -g')
        if (c%n_flags >= 2) &
            call assert(trim(c%flags(2)) == '-O0', 'flags_multiline_array: second flag = -O0')
        if (c%n_flags >= 3) &
            call assert(trim(c%flags(3)) == '-fsanitize=address', &
            'flags_multiline_array: third flag = -fsanitize=address')
        call fs_remove_tree(trim(dir))
    end subroutine test_flags_multiline_array

    subroutine test_preprocess_macros()
        type(fpm_config_t) :: c
        integer :: ierr, u
        character(len=*), parameter :: dir = '/tmp/fo_test_preprocess_macros'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "preprocess-macros"'
        write (u, '(a)') '[preprocess]'
        write (u, '(a)') 'cpp.macros = ["ENABLE_TUI=1", "WITH_FEATURE"]'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'preprocess_macros: parse succeeds')
        call assert(c%n_flags == 3, 'preprocess_macros: preprocessor plus definitions')
        if (c%n_flags >= 3) then
            call assert(trim(c%flags(1)) == '-cpp', &
                'preprocess_macros: preprocessing enabled for lowercase sources')
            call assert(trim(c%flags(2)) == '-DENABLE_TUI=1', &
                'preprocess_macros: value definition preserved')
            call assert(trim(c%flags(3)) == '-DWITH_FEATURE', &
                'preprocess_macros: flag definition preserved')
        end if
        call fs_remove_tree(dir)
    end subroutine test_preprocess_macros

    subroutine test_features_and_profiles()
        !! fpm's rules: the default profile joins debug and release, a custom
        !! profile and an explicit feature list stand alone, and a profile the
        !! manifest defines replaces the built-in profile flags.
        type(fpm_config_t) :: c
        integer :: ierr, u
        character(len=*), parameter :: dir = '/tmp/fo_test_features_and_profiles'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "features"'
        write (u, '(a)') '[features]'
        write (u, '(a)') 'baseline.preprocess.cpp.macros = ["BASELINE"]'
        write (u, '(a)') 'fast.flags = "-O2 -g0"'
        write (u, '(a)') 'fast.preprocess.cpp.macros = ["FAST"]'
        write (u, '(a)') '[features.par.dependencies]'
        write (u, '(a)') 'openmp = "*"'
        write (u, '(a)') '[profiles]'
        write (u, '(a)') 'default = ["baseline"]'
        write (u, '(a)') 'turbo = ["fast",'
        write (u, '(a)') '         "par"]'
        close (u)

        call fpm_feature_select('', '/nonexistent')
        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'features: implicit build parses')
        call assert(has_flag(c, '-DBASELINE') .and. .not. has_flag(c, '-DFAST'), &
            'features: the implicit build applies only the default profile')

        call fpm_feature_select('turbo', dir)
        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'features: custom profile parses')
        call assert(has_flag(c, '-O2') .and. has_flag(c, '-g0') .and. &
            has_flag(c, '-DFAST') .and. c%openmp, &
            'features: a custom profile applies its features')
        call assert(.not. has_flag(c, '-DBASELINE'), &
            'features: a custom profile leaves out the default profile')

        call fpm_feature_select('+par', dir)
        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0 .and. c%openmp .and. .not. has_flag(c, '-DFAST') &
            .and. .not. has_flag(c, '-DBASELINE'), &
            'features: an explicit list applies exactly its features')

        call fpm_feature_select('nosuch', dir)
        call fpm_config_parse(dir, c, ierr)
        call assert(ierr /= 0, 'features: an unknown profile fails the manifest')

        call assert(fpm_profile_known(dir, 'turbo') .and. &
            .not. fpm_profile_known(dir, 'release'), 'features: defined profiles are known')
        call assert(fpm_profile_flags_replaced(dir, 'turbo') .and. &
            .not. fpm_profile_flags_replaced(dir, 'release') .and. &
            .not. fpm_profile_flags_replaced(dir, ''), &
            'features: only manifest profiles replace the built-in flags')
        call fpm_feature_select('', '/nonexistent')
        call fs_remove_tree(dir)
    end subroutine test_features_and_profiles

    logical function has_flag(c, flag)
        type(fpm_config_t), intent(in) :: c
        character(len=*), intent(in) :: flag

        has_flag = any(c%flags(1:c%n_flags) == flag)
    end function has_flag

    subroutine test_per_test_arguments()
        type(fpm_config_t) :: c
        integer :: ierr, u
        character(len=4096) :: args
        character(len=*), parameter :: dir = '/tmp/fo_test_per_test_arguments'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "per-test-arguments"'
        write (u, '(a)') '[extra.fo.test-args]'
        write (u, '(a)') 'test_oracle = ["data/reference.csv", "two words"]'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        args = manifest_test_args(c, 'test_oracle')
        call assert(ierr == 0, 'per_test_arguments: parse succeeds')
        call assert(c%n_test_arg_sets == 1, 'per_test_arguments: one test mapping')
        call assert(trim(args) == 'data/reference.csv'//new_line('a')//'two words', &
            'per_test_arguments: argument boundaries are retained')
        call fs_remove_tree(dir)
    end subroutine test_per_test_arguments

    subroutine test_long_test_name()
        type(fpm_config_t) :: config
        character(len=512) :: dir
        character(len=:), allocatable :: long_name, parsed_name
        integer :: ierr, unit, status

        call make_tmpfile('fo-fpm-long-test-name', dir)
        call fs_make_dir(trim(dir), status)
        call assert(status == 0, 'long test name: fixture directory created')
        long_name = 'check_'//repeat('n', 700)
        open (newunit=unit, file=trim(dir)//'/fpm.toml', status='replace')
        write (unit, '(a)') 'name = "long-name-fixture"'
        write (unit, '(a)') '[[test]]'
        write (unit, '(a)') 'name = "'//long_name//'"'
        write (unit, '(a)') 'main = "test_long_name.f90"'
        close (unit)
        call fpm_config_parse(dir, config, ierr)
        parsed_name = manifest_test_name(config, 'test', 'test_long_name')
        call assert(ierr == 0 .and. parsed_name == long_name, &
            'long test name: manifest name survives parsing and selection')

        call fs_remove_tree(trim(dir))
    end subroutine test_long_test_name

    subroutine test_unbounded_arrays()
        type(fpm_config_t) :: config
        character(:), allocatable :: dir, value
        character(*), parameter :: flag = '-D'//repeat('x', 48)
        integer :: unit, ierr, i, layout

        call make_scratch('fo-fpm-unbounded-arrays', dir)
        do layout = 1, 2
            open (newunit=unit, file=dir//'/fpm.toml', status='replace')
            write (unit, '(a)') 'name = "unbounded-arrays"'
            write (unit, '(a)') '[build]'
            value = 'flags = ['
            do i = 1, 32
                value = value//'"'//flag//'",'
                if (layout == 1) then
                    write (unit, '(a)') value
                    value = ''
                end if
            end do
            write (unit, '(a)') value//']'
            write (unit, '(a)') '[install]'
            write (unit, '(a)') 'executable = ['
            do i = 1, 32
                write (unit, '(a)') '"'//repeat('program_name', 4)//'",'
            end do
            write (unit, '(a)') ']'
            close (unit)
            call fpm_config_parse(dir, config, ierr)
            call assert(ierr == 0, 'arrays over 1024 characters parse')
            call assert(config%n_flags == 32, 'all long-array flags survive')
            do i = 1, config%n_flags
                call assert(trim(config%flags(i)) == flag, &
                    'long-array flag is retained without truncation')
            end do
        end do
        call remove_tree(dir)
    end subroutine test_unbounded_arrays

    subroutine test_external_modules_array()
        !! libneo declares its system modules as a multi-line array; the parser
        !! has to keep every entry, not just the one on the opening line.
        type(fpm_config_t) :: c
        integer :: ierr, u
        character(len=*), parameter :: dir = '/tmp/fo_test_external_modules'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "external-modules"'
        write (u, '(a)') '[build]'
        write (u, '(a)') 'external-modules = ['
        write (u, '(a)') '    "netcdf", "hdf5",'
        write (u, '(a)') '    "omp_lib"'
        write (u, '(a)') ']'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'external_modules: parse succeeds')
        call assert(c%n_external_modules == 3, &
            'external_modules: all three entries survive the line breaks')
        if (c%n_external_modules == 3) then
            call assert(trim(c%external_modules(1)) == 'netcdf', &
                'external_modules: first entry')
            call assert(trim(c%external_modules(3)) == 'omp_lib', &
                'external_modules: last entry')
        end if
        call fs_remove_tree(dir)
    end subroutine test_external_modules_array

    subroutine test_implicit_typing_allowed()
        !! fpm defaults implicit-typing to false, so the strict flag applies.
        !! A manifest that sets it true is asking for the flag to be left off;
        !! recording only the false case silently ignored that request and made
        !! legacy fixed-form sources uncompilable.
        type(fpm_config_t) :: c
        integer :: ierr, u
        character(len=*), parameter :: dir = '/tmp/fo_test_implicit_typing'

        call fs_make_dir(dir)
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "implicit-typing"'
        write (u, '(a)') '[fortran]'
        write (u, '(a)') 'implicit-typing = true'
        write (u, '(a)') 'implicit-external = true'
        close (u)

        call fpm_config_parse(dir, c, ierr)
        call assert(ierr == 0, 'implicit_typing: parse succeeds')
        call assert(c%implicit_typing, 'implicit_typing: true is recorded')
        call assert(c%implicit_external, 'implicit_external: true is recorded')
        open (newunit=u, file=dir//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "implicit-typing-off"'
        write (u, '(a)') '[fortran]'
        write (u, '(a)') 'implicit-typing = false'
        close (u)
        call fpm_config_parse(dir, c, ierr)
        call assert(.not. c%implicit_typing, &
            'implicit_typing: false leaves the strict default in place')
        call fs_remove_tree(dir)
    end subroutine test_implicit_typing_allowed

end program test_fpm_config
