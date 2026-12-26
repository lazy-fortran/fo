program test_scan
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, &
        c_long_long
    use fo_scan, only: scan_unit_t, scan_file, scan_file_regex, scan_dir, &
        scan_dir_regex, is_slow_test, scan_dir_cached
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, join_path, make_directory, make_symlink
    use fo_test_harness, only: write_text, remove_path, current_directory
    use fo_test_harness, only: finish_assertions, set_mtime
    use fo_test_cli, only: resolve_driver, run_fo
    use fo_fs, only: fs_make_dir, fs_remove_file, fs_remove_tree, &
        fs_dir_trim_lru, fs_touch_if_older
    implicit none

    interface
        integer(c_int) function c_setenv(name, value, overwrite) &
            bind(C, name='fo_test_setenv')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function c_setenv

        integer(c_int) function c_chdir(path) bind(C, name='chdir')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
        end function c_chdir

        integer(c_long_long) function c_time(t) bind(C, name='time')
            import :: c_long_long
            integer(c_long_long), intent(in), optional :: t
        end function c_time
    end interface

    integer :: n_pass, n_fail

    n_pass = 0
    n_fail = 0

    call test_scan_use_statements()
    call test_scan_ast_and_regex_dag()
    call test_scan_ast_submodule_spans()
    call test_scan_parse_diagnostic_and_fallback()
    call test_forced_regex_with_fallback_permission()
    call test_scan_module_def()
    call test_scan_mixed_units()
    call test_scan_program_after_external_function()
    call test_scan_valid_source_fortfront_rejects()
    call test_scan_module_name_containing_procedure()
    call test_scan_submodule_def()
    call test_scan_external_subroutine_def()
    call test_scan_many_external_units()
    call test_scan_external_after_internal_with_unit_expression()
    call test_scan_contained_subroutine_keeps_program()
    call test_scan_program_def()
    call test_scan_program_assignment()
    call test_scan_intrinsic_skip()
    call test_slow_test_detection()
    call test_scan_dir_empty()
    call test_source_discovery_directory_cycle()
    call test_source_discovery_overlong_path()
    call test_scan_dir_path_with_spaces()
    call test_scan_dir_recovers_unparseable_source()
    call test_scan_dir_regex_legacy_source()
    call test_scan_dir_skips_nested_projects()
    call test_scan_dir_skips_build_outputs()
    call test_scan_dir_skips_agent_worktrees()
    call test_scan_cache_invalidates()
    call test_scan_cache_keeps_mixed_units()
    call test_cache_dir_trim()
    call test_scan_classifies_test_by_directory()

    write (output_unit, '(a,i0,a,i0,a)') 'scan: ', n_pass, ' pass, ', n_fail, ' fail'
    call finish_assertions()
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

    subroutine write_file(filename, lines, n_lines)
        character(len=*), intent(in) :: filename
        character(len=*), intent(in) :: lines(:)
        integer, intent(in) :: n_lines
        integer :: u, i

        open (newunit=u, file=filename, status='replace')
        do i = 1, n_lines
            write (u, '(a)') trim(lines(i))
        end do
        close (u)
    end subroutine write_file

    subroutine test_scan_valid_source_fortfront_rejects()
        !! A coarray assignment is valid Fortran that FortFront does not parse:
        !! the module, its uses and a following program are still read, and the
        !! compiler stays the judge of the source.
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(18)

        lines(1) = 'module Image_Work'
        lines(2) = '    use, intrinsic :: iso_fortran_env, only: dp => real64'
        lines(3) = '    use first_dep, only: a, &'
        lines(4) = '        ! a comment inside the continuation'
        lines(5) = '        & b'
        lines(6) = '    implicit none'
        lines(7) = 'contains'
        lines(8) = '    subroutine run()'
        lines(9) = '        use second_dep'
        lines(10) = '        integer :: x[*]'
        lines(11) = '        if (this_image() == 1) then'
        lines(12) = '            x[1] = 0'
        lines(13) = '        end if'
        lines(14) = '    end subroutine run'
        lines(15) = 'end module Image_Work'
        lines(16) = 'program driver'
        lines(17) = '    use image_work'
        lines(18) = 'end program driver'
        call make_tmp_path('fo_test_coarray_module', path, '.f90')
        call write_file(path, lines, 18)
        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'coarray_module: scanned')
        call assert(trim(info%module_name) == 'image_work', 'coarray_module: module')
        call assert(info%is_program .and. trim(info%program_name) == 'driver', &
            'coarray_module: program')
        call assert(info%has_other_units, 'coarray_module: program is another unit')
        call assert(info%n_deps == 3, 'coarray_module: three non-intrinsic uses')
        if (info%n_deps == 3) then
            call assert(trim(info%deps(1)) == 'first_dep' .and. &
                info%dependency_lines(1) == 3 .and. info%dependency_columns(1) == 5, &
                'coarray_module: continued use at its first line and column')
            call assert(trim(info%deps(2)) == 'second_dep' .and. &
                trim(info%deps(3)) == 'image_work', 'coarray_module: uses in order')
        end if
        call fs_remove_file(trim(path))
    end subroutine test_scan_valid_source_fortfront_rejects

    subroutine test_scan_program_after_external_function()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(8)

        lines(1) = 'integer function twice(n)'
        lines(2) = '    integer, intent(in) :: n'
        lines(3) = '    twice = 2*n'
        lines(4) = 'end function twice'
        lines(5) = 'program check_twice'
        lines(6) = '    integer, external :: twice'
        lines(7) = '    if (twice(2) /= 4) error stop 1'
        lines(8) = 'end program check_twice'
        call make_tmp_path('fo_test_external_first', path, '.f90')
        call write_file(path, lines, 8)
        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'external_first: no error')
        call assert(info%is_program, 'external_first: program is found')
        call assert(trim(info%program_name) == 'check_twice', &
            'external_first: program name')
        call fs_remove_file(trim(path))
    end subroutine test_scan_program_after_external_function

    subroutine test_scan_mixed_units()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(9)

        lines(1) = 'module mixed_mod'
        lines(2) = '    implicit none'
        lines(3) = 'contains'
        lines(4) = '    subroutine inner()'
        lines(5) = '    end subroutine inner'
        lines(6) = 'end module mixed_mod'
        lines(7) = 'subroutine outer_proc()'
        lines(8) = 'end subroutine outer_proc'
        lines(9) = ''
        call make_tmp_path('fo_test_mixed', path, '.f90')
        call write_file(path, lines, 9)
        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_mixed: no error')
        call assert(info%has_other_units, &
            'scan_mixed: module plus external procedure is flagged')
        lines(7) = ''
        lines(8) = ''
        call write_file(path, lines, 9)
        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_module_only: no error')
        call assert(.not. info%has_other_units, &
            'scan_module_only: contained procedures are not other units')
        call fs_remove_file(trim(path))
    end subroutine test_scan_mixed_units

    subroutine test_scan_use_statements()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(5)

        lines(1) = 'module foo'
        lines(2) = '    use bar, only: x'
        lines(3) = '    use baz'
        lines(4) = '    implicit none'
        lines(5) = 'end module foo'
        call make_tmp_path('fo_test_use', path, '.f90')
        call write_file(path, lines, 5)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_use: no error')
        call assert(trim(info%module_name) == 'foo', 'scan_use: module name')
        call assert(info%n_deps == 2, 'scan_use: 2 deps')
        call assert(trim(info%deps(1)) == 'bar', 'scan_use: dep 1 is bar')
        call assert(trim(info%deps(2)) == 'baz', 'scan_use: dep 2 is baz')
        call fs_remove_file(trim(path))
    end subroutine test_scan_use_statements

    subroutine test_scan_ast_and_regex_dag()
        type(scan_unit_t) :: ast_info, regex_info
        integer :: ierr
        character(len=512) :: path, diagnostic
        character(len=80) :: lines(5)

        lines(1) = 'module scan_ast_mod'
        lines(2) = '    use dep_mod, only: local_name => imported_name'
        lines(3) = '    use other_mod'
        lines(4) = '    implicit none'
        lines(5) = 'end module scan_ast_mod'
        call make_tmp_path('fo_test_ast_scan', path, '.f90')
        call write_file(path, lines, 5)

        call scan_file(path, ast_info, ierr, diagnostic=diagnostic)
        call assert(ierr == 0, 'scan_ast: compiler query path succeeds')
        call assert(trim(ast_info%module_name) == 'scan_ast_mod', &
            'scan_ast: module name')
        call assert(ast_info%n_deps == 2, 'scan_ast: two dependencies')
        call assert(trim(ast_info%deps(1)) == 'dep_mod', &
            'scan_ast: only dependency')
        call assert(trim(ast_info%deps(2)) == 'other_mod', &
            'scan_ast: second dependency')
        call assert(ast_info%source_line == 1 .and. ast_info%source_column > 0, &
            'scan_ast: module source span')
        call assert(ast_info%dependency_lines(1) == 2 .and. &
            ast_info%dependency_columns(1) > 0, &
            'scan_ast: first USE source span')

        call scan_file_regex(path, regex_info, ierr)
        call assert(ierr == 0, 'scan_regex: bootstrap path succeeds')
        call assert(trim(regex_info%module_name) == trim(ast_info%module_name), &
            'scan_compare: module names agree')
        call assert(regex_info%n_deps == ast_info%n_deps, &
            'scan_compare: dependency counts agree')
        call assert(all(regex_info%deps(1:ast_info%n_deps) == &
            ast_info%deps(1:ast_info%n_deps)), &
            'scan_compare: dependency DAG agrees')
        call fs_remove_file(trim(path))
    end subroutine test_scan_ast_and_regex_dag

    subroutine test_scan_ast_submodule_spans()
        type(scan_unit_t) :: ast_info, regex_info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(4)

        lines(1) = 'submodule (parent_mod:parent_sub) child_sub'
        lines(2) = '    use child_dep, only: value'
        lines(3) = '    implicit none'
        lines(4) = 'end submodule child_sub'
        call make_tmp_path('fo_test_ast_submodule', path, '.f90')
        call write_file(path, lines, 4)

        call scan_file(path, ast_info, ierr)
        call assert(ierr == 0, 'scan_submodule_ast: compiler query path succeeds')
        call assert(trim(ast_info%module_name) == 'child_sub', &
            'scan_submodule_ast: submodule name')
        call assert(ast_info%n_deps == 3, &
            'scan_submodule_ast: ancestry and USE dependencies')
        call assert(trim(ast_info%deps(1)) == 'parent_mod', &
            'scan_submodule_ast: ancestor module dependency')
        call assert(trim(ast_info%deps(2)) == 'parent_sub', &
            'scan_submodule_ast: immediate parent dependency')
        call assert(trim(ast_info%deps(3)) == 'child_dep', &
            'scan_submodule_ast: USE dependency')
        call assert(ast_info%source_line == 1 .and. &
            ast_info%dependency_lines(1) == 1 .and. &
            ast_info%dependency_lines(2) == 1 .and. &
            ast_info%dependency_lines(3) == 2, &
            'scan_submodule_ast: source spans')

        call scan_file_regex(path, regex_info, ierr)
        call assert(ierr == 0, 'scan_submodule_regex: bootstrap path succeeds')
        call assert(regex_info%n_deps == ast_info%n_deps .and. &
            all(regex_info%deps(1:3) == ast_info%deps(1:3)), &
            'scan_submodule_compare: dependency DAG agrees')
        call fs_remove_file(trim(path))
    end subroutine test_scan_ast_submodule_spans

    subroutine test_scan_parse_diagnostic_and_fallback()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path, diagnostic
        character(len=80) :: lines(4)

        ! The broken statement stands outside the module, so the line reader
        ! leaves the source to FortFront.
        lines(1) = 'module broken_scan'
        lines(2) = '    use broken_dep, only: value'
        lines(3) = 'end module broken_scan'
        lines(4) = 'integer :: value ='
        call make_tmp_path('fo_test_scan_failure', path, '.f90')
        call write_file(path, lines, 4)

        call scan_file(path, info, ierr, diagnostic=diagnostic)
        call assert(ierr /= 0, 'scan_failure: compiler parse fails')
        call assert(len_trim(diagnostic) > 0, &
            'scan_failure: compiler diagnostic is returned')

        call scan_file(path, info, ierr, allow_regex_fallback=.true., &
            diagnostic=diagnostic)
        call assert(ierr == 0, 'scan_failure: explicit regex fallback succeeds')
        call assert(trim(info%module_name) == 'broken_scan' .and. &
            trim(info%deps(1)) == 'broken_dep', &
            'scan_failure: fallback preserves bootstrap DAG')
        call fs_remove_file(trim(path))
    end subroutine test_scan_parse_diagnostic_and_fallback

    subroutine test_forced_regex_with_fallback_permission()
        type(scan_unit_t) :: info
        integer :: ierr, env_status
        character(len=512) :: path
        character(len=64) :: previous_policy
        character(len=80) :: lines(3)

        previous_policy = ''
        call get_environment_variable('FO_SCAN_FALLBACK', previous_policy)
        lines(1) = 'module forced_regex_module'
        lines(2) = 'use forced_regex_dependency'
        lines(3) = 'end module forced_regex_module'
        call make_tmp_path('fo_test_forced_regex', path, '.f90')
        call write_file(path, lines, 3)
        env_status = int(c_setenv('FO_SCAN_FALLBACK'//c_null_char, &
            'regex'//c_null_char, 1_c_int))
        call assert(env_status == 0, 'forced_regex: set scanner policy')
        call scan_file(path, info, ierr, allow_regex_fallback=.true.)
        call assert(ierr == 0, 'forced_regex: permitted scanner succeeds')
        call assert(info%has_other_units, &
            'forced_regex: lexical scan retains unknown nesting')
        call assert(trim(info%module_name) == 'forced_regex_module' .and. &
            info%n_deps == 1 .and. &
            trim(info%deps(1)) == 'forced_regex_dependency', &
            'forced_regex: module and dependency retained')
        call scan_file(path, info, ierr, allow_regex_fallback=.false.)
        call assert(ierr == 0 .and. .not. info%has_other_units, &
            'forced_regex: explicit mandatory AST still takes precedence')
        env_status = int(c_setenv('FO_SCAN_FALLBACK'//c_null_char, &
            trim(previous_policy)//c_null_char, 1_c_int))
        call assert(env_status == 0, 'forced_regex: restore scanner policy')
        call fs_remove_file(trim(path))
    end subroutine test_forced_regex_with_fallback_permission

    subroutine test_scan_module_def()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(3)

        lines(1) = 'module my_module'
        lines(2) = '    implicit none'
        lines(3) = 'end module my_module'
        call make_tmp_path('fo_test_mod', path, '.f90')
        call write_file(path, lines, 3)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_mod: no error')
        call assert(trim(info%module_name) == 'my_module', 'scan_mod: name')
        call assert(info%n_deps == 0, 'scan_mod: no deps')
        call assert(.not. info%is_program, 'scan_mod: not a program')
        call fs_remove_file(trim(path))
    end subroutine test_scan_module_def

    subroutine test_scan_module_name_containing_procedure()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(3)

        lines(1) = 'module ast_nodes_procedure'
        lines(2) = '    implicit none'
        lines(3) = 'end module ast_nodes_procedure'
        call make_tmp_path('fo_test_proc_name', path, '.f90')
        call write_file(path, lines, 3)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_proc_name: no error')
        call assert(trim(info%module_name) == 'ast_nodes_procedure', &
            'scan_proc_name: module name')
        call fs_remove_file(trim(path))

        lines(1) = 'module procedure_classification'
        lines(2) = '    implicit none'
        lines(3) = 'end module procedure_classification'
        call make_tmp_path('fo_test_proc_prefix', path, '.f90')
        call write_file(path, lines, 3)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_proc_prefix: no error')
        call assert(trim(info%module_name) == 'procedure_classification', &
            'scan_proc_prefix: module name')
        call fs_remove_file(trim(path))
    end subroutine test_scan_module_name_containing_procedure

    subroutine test_scan_submodule_def()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(3)

        lines(1) = 'submodule (semantic_analyzer) semantic_analyzer_context_impl'
        lines(2) = '    implicit none'
        lines(3) = 'end submodule semantic_analyzer_context_impl'
        call make_tmp_path('fo_test_submodule', path, '.f90')
        call write_file(path, lines, 3)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_submodule: no error')
        call assert(trim(info%module_name) == 'semantic_analyzer_context_impl', &
            'scan_submodule: submodule name')
        call assert(info%n_deps == 1, 'scan_submodule: one parent dependency')
        call assert(trim(info%deps(1)) == 'semantic_analyzer', &
            'scan_submodule: parent dependency')
        call fs_remove_file(trim(path))
    end subroutine test_scan_submodule_def

    subroutine test_scan_external_subroutine_def()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(3)

        lines(1) = 'subroutine ensure_if_do_registration_bridge()'
        lines(2) = '    implicit none'
        lines(3) = 'end subroutine ensure_if_do_registration_bridge'
        call make_tmp_path('fo_test_external_subroutine', path, '.f90')
        call write_file(path, lines, 3)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_external_subroutine: no error')
        call assert(trim(info%module_name) == 'ensure_if_do_registration_bridge', &
            'scan_external_subroutine: procedure name')
        call fs_remove_file(trim(path))
    end subroutine test_scan_external_subroutine_def

    subroutine test_scan_many_external_units()
        ! f90wrap wrappers hold more than 100 external procedures; FortFront
        ! #3042 overflowed its range table on them during campaign discovery.
        integer, parameter :: n_units = 150
        type(scan_unit_t) :: info
        integer :: ierr, i
        character(len=512) :: path
        character(len=80) :: lines(3*n_units)
        character(len=16) :: label

        do i = 1, n_units
            write (label, '(i0)') i
            lines(3*i - 2) = 'subroutine f90wrap_unit_'//trim(label)//'()'
            lines(3*i - 1) = '    implicit none'
            lines(3*i) = 'end subroutine f90wrap_unit_'//trim(label)
        end do
        call make_tmp_path('fo_test_many_external_units', path, '.f90')
        call write_file(path, lines, 3*n_units)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_many_external_units: no error')
        call assert(trim(info%module_name) == 'f90wrap_unit_1', &
            'scan_many_external_units: first procedure name')
        call fs_remove_file(trim(path))
    end subroutine test_scan_many_external_units

    subroutine test_scan_external_after_internal_with_unit_expression()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(13)

        lines(1) = 'subroutine potato_style(iunit)'
        lines(2) = '    implicit none'
        lines(3) = '    integer, intent(in) :: iunit'
        lines(4) = '    write (iunit + 1000, *) iunit'
        lines(5) = 'contains'
        lines(6) = '    subroutine helper()'
        lines(7) = '        implicit none'
        lines(8) = '    end subroutine helper'
        lines(9) = 'end subroutine potato_style'
        lines(10) = ''
        lines(11) = 'subroutine following_external()'
        lines(12) = '    implicit none'
        lines(13) = 'end subroutine following_external'
        call make_tmp_path('fo_test_potato_style', path, '.f90')
        call write_file(path, lines, 13)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, &
            'scan_potato_style: AST scanner accepts valid source')
        call assert(trim(info%module_name) == 'potato_style', &
            'scan_potato_style: host remains the primary external unit')
        call fs_remove_file(trim(path))
    end subroutine test_scan_external_after_internal_with_unit_expression

    subroutine test_scan_contained_subroutine_keeps_program()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(6)

        lines(1) = 'program test_named'
        lines(2) = 'contains'
        lines(3) = 'subroutine helper()'
        lines(4) = 'end subroutine helper'
        lines(5) = 'end program test_named'
        lines(6) = ''
        call make_tmp_path('fo_test_contained_subroutine', path, '.f90')
        call write_file(path, lines, 5)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_contained_subroutine: no error')
        call assert(trim(info%program_name) == 'test_named', &
            'scan_contained_subroutine: program name')
        call assert(len_trim(info%module_name) == 0, &
            'scan_contained_subroutine: no external unit')
        call fs_remove_file(trim(path))
    end subroutine test_scan_contained_subroutine_keeps_program

    subroutine test_scan_program_def()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(4)

        lines(1) = 'program main'
        lines(2) = '    use utils, only: helper'
        lines(3) = '    implicit none'
        lines(4) = 'end program main'
        call make_tmp_path('fo_test_prog', path, '.f90')
        call write_file(path, lines, 4)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_prog: no error')
        call assert(trim(info%program_name) == 'main', 'scan_prog: name')
        call assert(info%is_program, 'scan_prog: is program')
        call assert(info%n_deps == 1, 'scan_prog: 1 dep')
        call assert(trim(info%deps(1)) == 'utils', 'scan_prog: dep is utils')
        call fs_remove_file(trim(path))
    end subroutine test_scan_program_def

    subroutine test_scan_program_assignment()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(7)

        lines(1) = 'module command_helper'
        lines(2) = 'contains'
        lines(3) = 'subroutine normalize(command)'
        lines(4) = 'character(len=*), intent(inout) :: command'
        lines(5) = 'character(len=512) :: program'
        lines(6) = 'program = adjustl(command)'
        lines(7) = 'end subroutine; end module command_helper'
        call make_tmp_path('fo_test_program_assignment', path, '.f90')
        call write_file(path, lines, size(lines))
        call scan_file_regex(path, info, ierr)
        call assert(ierr == 0, 'scan_program_assignment: no error')
        call assert(.not. info%is_program, &
            'scan_program_assignment: module is not a main program')
        call assert(len_trim(info%program_name) == 0, &
            'scan_program_assignment: no program name from assignment')
        call assert(trim(info%module_name) == 'command_helper', &
            'scan_program_assignment: module provider preserved')

        lines(1) = 'PROGRAM Main_2 ! actual program declaration'
        lines(2) = 'implicit none'
        lines(3) = 'character(len=512) :: program'
        lines(4) = 'PROGRAM = "command"'
        lines(5) = 'program = adjustl(program)'
        lines(6) = 'end program Main_2'
        lines(7) = ''
        call write_file(path, lines, size(lines))
        call scan_file_regex(path, info, ierr)
        call assert(ierr == 0, 'scan_program_assignment: program has no error')
        call assert(info%is_program, &
            'scan_program_assignment: actual declaration is a main program')
        call assert(trim(info%program_name) == 'main_2', &
            'scan_program_assignment: assignments preserve the actual name')

        lines(1) = 'PROGRAM Main_2; implicit none'
        lines(2) = ''
        call write_file(path, lines, size(lines))
        call scan_file_regex(path, info, ierr)
        call assert(ierr == 0, 'scan_program_assignment: semicolon has no error')
        call assert(info%is_program, &
            'scan_program_assignment: semicolon preserves the main program')
        call assert(trim(info%program_name) == 'main_2', &
            'scan_program_assignment: semicolon ends the program declaration')
        call fs_remove_file(trim(path))
    end subroutine test_scan_program_assignment

    subroutine test_scan_intrinsic_skip()
        type(scan_unit_t) :: info
        integer :: ierr
        character(len=512) :: path
        character(len=80) :: lines(5)

        lines(1) = 'module calc'
        lines(2) = '    use, intrinsic :: iso_fortran_env, only: dp => real64'
        lines(3) = '    use my_lib'
        lines(4) = '    implicit none'
        lines(5) = 'end module calc'
        call make_tmp_path('fo_test_intrinsic', path, '.f90')
        call write_file(path, lines, 5)

        call scan_file(path, info, ierr)
        call assert(ierr == 0, 'scan_intrinsic: no error')
        call assert(info%n_deps == 1, 'scan_intrinsic: 1 dep (intrinsic skipped)')
        call assert(trim(info%deps(1)) == 'my_lib', 'scan_intrinsic: dep is my_lib')
        call fs_remove_file(trim(path))
    end subroutine test_scan_intrinsic_skip

    subroutine test_slow_test_detection()
        ! *_slow suffix
        call assert(is_slow_test('test_integration_slow'), &
            'slow: test_integration_slow is slow')
        call assert(is_slow_test('perf_slow'), &
            'slow: perf_slow is slow')

        ! *_slow_* infix
        call assert(is_slow_test('test_slow_network'), &
            'slow: test_slow_network is slow')
        call assert(is_slow_test('my_slow_test'), &
            'slow: my_slow_test is slow')

        ! not slow
        call assert(.not. is_slow_test('test_fast'), &
            'slow: test_fast is not slow')
        call assert(.not. is_slow_test('test_slowly'), &
            'slow: test_slowly is not slow')
        call assert(.not. is_slow_test('slowtest'), &
            'slow: slowtest is not slow')
        call assert(.not. is_slow_test('test_cache'), &
            'slow: test_cache is not slow')
    end subroutine test_slow_test_detection

    subroutine test_scan_dir_empty()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr
        character(len=512) :: dir

        call make_tmp_path('fo_test_empty_dir', dir, '')
        call fs_remove_tree(trim(dir))
        call fs_make_dir(trim(dir))

        call scan_dir(dir, units, n_units, ierr)
        call assert(ierr == 0, 'empty_dir: no error')
        call assert(n_units == 0, 'empty_dir: 0 files')

        call fs_remove_tree(trim(dir))
    end subroutine test_scan_dir_empty

    subroutine test_source_discovery_directory_cycle()
        type(string_list_t) :: arguments
        type(process_result_t) :: result
        character(:), allocatable :: root, cache, driver

        call make_scratch('fo-scan-cycle', root)
        call make_scratch('fo-scan-cycle-cache', cache)
        call make_directory(join_path(root, 'src/nested'))
        call write_text(join_path(root, 'src/probe.f90'), &
            'program scan_cycle_probe' // new_line('a') // &
            'end program scan_cycle_probe' // new_line('a'))
        call write_text(join_path(root, 'src/nested/support.f90'), &
            'module scan_cycle_support' // new_line('a') // &
            'implicit none' // new_line('a') // &
            'end module scan_cycle_support' // new_line('a'))
        call make_symlink('probe.f90', join_path(root, 'src/probe_alias.f90'))
        call make_symlink('..', join_path(root, 'src/nested/back_to_src'))

        call resolve_driver(driver)
        call list_add(arguments, 'info')
        call run_fo(driver, arguments, root, cache, result, timeout_ms=1500)

        call assert(.not. result%runner_failed, &
            'source cycle: public info process starts')
        call assert(result%reaped, 'source cycle: public info child is reaped')
        call assert(.not. result%timed_out, &
            'source cycle: repeated directory identity terminates promptly')
        call assert(result%exit_code == 0, &
            'source cycle: public info succeeds')
        call assert(index(result%stdout, 'files: 3') > 0, &
            'source cycle: nested source and regular-file symlink are discovered')
        call assert(result%elapsed_ms < 1500, &
            'source cycle: public info completes inside its bound')

        call remove_tree(root)
        call remove_tree(cache)
    end subroutine test_source_discovery_directory_cycle

    subroutine test_source_discovery_overlong_path()
        type(string_list_t) :: arguments
        type(process_result_t) :: result
        character(:), allocatable :: root, cache, driver, path, original_dir
        character(len=200) :: segment
        integer :: depth, i, change_status

        call make_scratch('fo-scan-overlong', root)
        call make_scratch('fo-scan-overlong-cache', cache)
        call make_directory(join_path(root, 'src'))
        call write_text(join_path(root, 'src/short.f90'), &
            'module scan_short_source' // new_line('a') // &
            'implicit none' // new_line('a') // &
            'end module scan_short_source' // new_line('a'))
        call current_directory(original_dir)

        segment = repeat('a', len(segment))
        path = root
        depth = 0
        change_status = change_directory(root)
        call assert(change_status == 0, 'source path length: enter fixture root')
        do while (len(path) < 4200 .and. change_status == 0)
            call make_directory(segment)
            change_status = change_directory(segment)
            if (change_status == 0) then
                depth = depth + 1
                path = join_path(path, segment)
            end if
        end do
        call assert(change_status == 0, 'source path length: create nested path')
        call assert(len(path) > 4096, &
            'source path length: fixture exceeds the scanner path capacity')
        if (change_status == 0) then
            call write_text('deep.f90', &
                'module scan_deep_source' // new_line('a') // &
                'implicit none' // new_line('a') // &
                'end module scan_deep_source' // new_line('a'))
        end if

        change_status = change_directory(root)
        call assert(change_status == 0, 'source path length: return to fixture root')
        call resolve_driver(driver)
        call list_add(arguments, 'info')
        call run_fo(driver, arguments, root, cache, result, timeout_ms=1500)

        call assert(.not. result%runner_failed, &
            'source path length: public info process starts')
        call assert(result%reaped, 'source path length: public info child is reaped')
        call assert(.not. result%timed_out, &
            'source path length: rejection stays bounded')
        call assert(index(result%stderr, &
            'fo: source scan path exceeds supported length') > 0, &
            'source path length: truncation has an explicit diagnostic')
        call assert(index(result%stdout, 'files:') == 0, &
            'source path length: partial inventory is not reported')

        change_status = change_directory(root)
        if (change_status == 0) then
            do i = 1, depth
                change_status = change_directory(segment)
                if (change_status /= 0) exit
            end do
        end if
        if (change_status == 0) then
            call remove_path('deep.f90')
            do i = depth, 1, -1
                change_status = change_directory('..')
                if (change_status /= 0) exit
                call remove_tree(segment)
            end do
        end if
        call assert(change_status == 0, 'source path length: remove deep fixture')
        change_status = change_directory(original_dir)
        call assert(change_status == 0, 'source path length: restore test directory')
        call remove_tree(root)
        call remove_tree(cache)
    end subroutine test_source_discovery_overlong_path

    subroutine test_scan_dir_path_with_spaces()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr, n_tests
        character(len=512) :: base_dir, dir
        character(len=80) :: lib_lines(3), test_lines(3)

        call make_tmp_path('fo_test_scan_spaces', base_dir, '')
        dir = trim(base_dir)//' path with spaces'
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        call make_dir(trim(dir)//'/test')

        lib_lines(1) = 'module lib'
        lib_lines(2) = 'implicit none'
        lib_lines(3) = 'end module lib'
        call write_file(trim(dir)//'/src/lib.f90', lib_lines, 3)

        test_lines(1) = 'program test_fast'
        test_lines(2) = 'use lib'
        test_lines(3) = 'end program test_fast'
        call write_file(trim(dir)//'/test/test_fast.f90', test_lines, 3)

        call scan_dir(dir, units, n_units, ierr)
        n_tests = count(units(1:n_units)%is_test)
        call assert(ierr == 0, 'scan spaces: no error')
        call assert(n_units == 2, 'scan spaces: finds source files')
        call assert(n_tests == 1, 'scan spaces: marks test file')

        call remove_tree(dir)
    end subroutine test_scan_dir_path_with_spaces

    subroutine test_scan_dir_recovers_unparseable_source()
        !! A source the front end cannot parse must still reach the build
        !! graph. Dropping it silently produces a missing-module error in an
        !! unrelated file, which is what a BLOCK construct used to do.
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr, i, found
        character(len=512) :: dir
        character(len=80) :: hard_lines(4), user_lines(4)

        call make_tmp_path('fo_test_scan_recover', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')

        hard_lines(1) = 'module hard_unit'
        hard_lines(2) = 'implicit none'
        hard_lines(3) = 'integer :: value ='
        hard_lines(4) = 'end module hard_unit'
        call write_file(trim(dir)//'/src/hard_unit.f90', hard_lines, 4)

        user_lines(1) = 'module user_unit'
        user_lines(2) = 'use hard_unit'
        user_lines(3) = 'implicit none'
        user_lines(4) = 'end module user_unit'
        call write_file(trim(dir)//'/src/user_unit.f90', user_lines, 4)

        call scan_dir(dir, units, n_units, ierr)
        found = 0
        do i = 1, n_units
            if (trim(units(i)%module_name) == 'hard_unit') found = i
        end do
        call assert(ierr == 0, 'scan recover: no error')
        call assert(n_units == 2, 'scan recover: keeps both units')
        call assert(found > 0, 'scan recover: reports the module name')

        call remove_tree(dir)
    end subroutine test_scan_dir_recovers_unparseable_source

    subroutine test_scan_dir_regex_legacy_source()
        !! Dependency repair must not send compiler-valid legacy syntax through
        !! the optional frontend. Its line scanner still has the exact module
        !! and USE information needed to extend the native DAG.
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr
        character(len=512) :: dir
        character(len=120) :: lines(9), support_lines(3)
        character(len=120) :: short_source(1)

        call make_tmp_path('fo_test_scan_regex_only', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir))

        lines(1) = 'module legacy_dependency'
        lines(2) = '    use legacy_support, only: value'
        lines(3) = '    implicit none'
        lines(4) = 'contains'
        lines(5) = '    subroutine emit_value()'
        lines(6) = '        write (*, 10) value'
        lines(7) = '    10 format (i0)'
        lines(8) = '    end subroutine emit_value'
        lines(9) = 'end module legacy_dependency'
        call write_file(trim(dir)//'/legacy_dependency.f90', lines, 9)

        support_lines(1) = 'module legacy_support'
        support_lines(2) = '    integer, parameter :: value = 1'
        support_lines(3) = 'end module legacy_support'
        call write_file(trim(dir)//'/legacy_support.f90', support_lines, 3)
        short_source(1) = 'module legacy_short_extension'
        call write_file(trim(dir)//'/legacy_short_extension.f', short_source, 1)
        short_source(1) = 'module legacy_upper_extension'
        call write_file(trim(dir)//'/legacy_upper_extension.F', short_source, 1)
        short_source(1) = 'module legacy_upper_90_extension'
        call write_file(trim(dir)//'/legacy_upper_90_extension.F90', short_source, 1)

        call scan_dir_regex(dir, units, n_units, ierr)
        call assert(ierr == 0, 'scan regex-only: no error')
        call assert(n_units == 5, 'scan regex-only: finds all Fortran suffixes')
        call assert(trim(units(1)%module_name) == 'legacy_dependency', &
            'scan regex-only: preserves module name')
        call assert(units(1)%n_deps == 1 .and. &
            trim(units(1)%deps(1)) == 'legacy_support', &
            'scan regex-only: preserves USE dependency')

        call remove_tree(dir)
    end subroutine test_scan_dir_regex_legacy_source

    subroutine test_scan_dir_skips_nested_projects()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr, u
        character(len=512) :: dir
        character(len=80) :: root_lines(3), nested_lines(3)

        call make_tmp_path('fo_test_nested_project', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        call make_dir(trim(dir)//'/bench/nested/src')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "root"'
        close (u)
        open (newunit=u, file=trim(dir)//'/bench/nested/fpm.toml', &
            status='replace')
        write (u, '(a)') 'name = "nested"'
        close (u)

        root_lines(1) = 'module root_mod'
        root_lines(2) = 'implicit none'
        root_lines(3) = 'end module root_mod'
        call write_file(trim(dir)//'/src/root_mod.f90', root_lines, 3)

        nested_lines(1) = 'module nested_mod'
        nested_lines(2) = 'implicit none'
        nested_lines(3) = 'end module nested_mod'
        call write_file(trim(dir)//'/bench/nested/src/nested_mod.f90', &
            nested_lines, 3)

        call scan_dir(dir, units, n_units, ierr)
        call assert(ierr == 0, 'nested project: no scan error')
        call assert(n_units == 1, 'nested project: nested fpm tree skipped')
        call assert(trim(units(1)%module_name) == 'root_mod', &
            'nested project: root module remains')

        call remove_tree(dir)
    end subroutine test_scan_dir_skips_nested_projects

    subroutine test_scan_dir_skips_build_outputs()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr, u
        character(len=512) :: dir
        character(len=80) :: root_lines(3), generated_lines(3)
        logical :: ci_fs

        call make_tmp_path('fo_test_build_outputs', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        ! On a case-insensitive filesystem (macOS default) 'SRC' aliases 'src',
        ! so the uppercase-SRC fixture would merge into the real source dir and
        ! its vendored tree would be reached below the depth-0 skip. Detect it
        ! with a probe and exercise the SRC case only where it is distinct.
        open (newunit=u, file=trim(dir)//'/src/.fo_probe', status='replace')
        close (u)
        inquire (file=trim(dir)//'/SRC/.fo_probe', exist=ci_fs)
        call make_dir(trim(dir)//'/build/_deps/libneo-src/src')
        call make_dir(trim(dir)//'/build_axisheal/dependencies/libneo/src')
        call make_dir(trim(dir)//'/build-mgd/deps-src/hdf5/src')
        if (.not. ci_fs) call make_dir(trim(dir)//'/SRC/libneo/src')

        open (newunit=u, file=trim(dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "root"'
        close (u)

        root_lines(1) = 'module root_mod'
        root_lines(2) = 'implicit none'
        root_lines(3) = 'end module root_mod'
        call write_file(trim(dir)//'/src/root_mod.f90', root_lines, 3)

        generated_lines(1) = 'module generated_mod'
        generated_lines(2) = 'implicit none'
        generated_lines(3) = 'end module generated_mod'
        call write_file(trim(dir)//'/build/_deps/libneo-src/src/generated_mod.f90', &
            generated_lines, 3)
        call write_file(trim(dir)//'/build_axisheal/dependencies/libneo/src/generated_mod.f90', &
            generated_lines, 3)
        call write_file(trim(dir)//'/build-mgd/deps-src/hdf5/src/generated_mod.f90', &
            generated_lines, 3)
        if (.not. ci_fs) call write_file(trim(dir)//'/SRC/libneo/src/generated_mod.f90', &
            generated_lines, 3)

        call scan_dir(dir, units, n_units, ierr)
        call assert(ierr == 0, 'build outputs: no scan error')
        call assert(n_units == 1, 'build outputs: generated trees skipped')
        call assert(trim(units(1)%module_name) == 'root_mod', &
            'build outputs: root module remains')

        call remove_tree(dir)
    end subroutine test_scan_dir_skips_build_outputs

    subroutine test_scan_dir_skips_agent_worktrees()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr
        character(len=512) :: dir
        character(len=80) :: root_lines(3), nested_lines(3)

        call make_tmp_path('fo_test_agent_worktree', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        call make_dir(trim(dir)//'/.claude/worktrees/wf/src')

        root_lines(1) = 'module root_mod'
        root_lines(2) = 'implicit none'
        root_lines(3) = 'end module root_mod'
        call write_file(trim(dir)//'/src/root_mod.f90', root_lines, 3)

        nested_lines(1) = 'module ghost_mod'
        nested_lines(2) = 'implicit none'
        nested_lines(3) = 'end module ghost_mod'
        call write_file(trim(dir)//'/.claude/worktrees/wf/src/ghost_mod.f90', &
            nested_lines, 3)

        call scan_dir(dir, units, n_units, ierr)
        call assert(ierr == 0, 'agent worktree: no scan error')
        call assert(n_units == 1, 'agent worktree: hidden worktree skipped')
        call assert(trim(units(1)%module_name) == 'root_mod', &
            'agent worktree: root module remains')

        call remove_tree(dir)
    end subroutine test_scan_dir_skips_agent_worktrees

    subroutine test_scan_cache_invalidates()
        type(scan_unit_t), allocatable :: units(:)
        integer :: n_units, ierr
        character(len=512) :: dir
        character(len=80) :: lines(3)

        call make_tmp_path('fo_test_scan_cache', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        lines = [character(len=80) :: 'module first_mod', 'implicit none', &
            'end module first_mod']
        call write_file(trim(dir)//'/src/unit.f90', lines, 3)
        call scan_dir(dir, units, n_units, ierr)
        call assert(ierr == 0 .and. n_units == 1, &
            'scan cache: initial scan succeeds')
        call assert(trim(units(1)%module_name) == 'first_mod', &
            'scan cache: initial metadata')

        lines = [character(len=80) :: 'module replacement_mod', 'implicit none', &
            'end module replacement_mod']
        call write_file(trim(dir)//'/src/unit.f90', lines, 3)
        call scan_dir(dir, units, n_units, ierr)
        call assert(trim(units(1)%module_name) == 'replacement_mod', &
            'scan cache: changed source invalidates metadata')

        call write_file(trim(dir)//'/src/second.f90', lines, 3)
        call scan_dir(dir, units, n_units, ierr)
        call assert(n_units == 2, 'scan cache: added source invalidates file list')
        call remove_tree(dir)
    end subroutine test_scan_cache_invalidates

    subroutine test_cache_dir_trim()
        !! The scan cache directory is bounded least recently used first:
        !! the oldest files go down to 80 % of the cap, old temporaries go,
        !! young temporaries stay, a stamp limits the walk rate and a touched
        !! (recently read) file outlives older ones.
        character(len=512) :: dir
        character(len=1000) :: payload(1)
        character(len=1) :: names(6) = ['a', 'b', 'c', 'd', 'e', 'f']
        integer(c_long_long) :: now
        integer :: i, removed

        call make_tmp_path('fo_test_cache_trim', dir, '')
        call remove_tree(dir)
        call make_dir(dir)
        payload(1) = repeat('x', 999)
        now = c_time()
        do i = 1, 5
            call write_file(trim(dir)//'/'//names(i), payload, 1)
            call set_mtime(trim(dir)//'/'//names(i), &
                (now - 6000_c_long_long + 1000_c_long_long*i)*1000000000_c_long_long)
        end do
        call write_file(trim(dir)//'/young.tmp-1-2-3', payload, 1)
        call write_file(trim(dir)//'/old.tmp-1-2-3', payload, 1)
        call set_mtime(trim(dir)//'/old.tmp-1-2-3', &
            (now - 7200_c_long_long)*1000000000_c_long_long)
        removed = fs_dir_trim_lru(dir, 3000_c_long_long, 300)
        call assert(removed == 4, 'cache trim: three oldest and one old temp go')
        call assert(.not. exists(trim(dir)//'/a') .and. &
            .not. exists(trim(dir)//'/b') .and. .not. exists(trim(dir)//'/c'), &
            'cache trim: least recently used files are removed')
        call assert(exists(trim(dir)//'/d') .and. exists(trim(dir)//'/e'), &
            'cache trim: recently used files stay within 80 % of the cap')
        call assert(.not. exists(trim(dir)//'/old.tmp-1-2-3'), &
            'cache trim: an old temporary is removed')
        call assert(exists(trim(dir)//'/young.tmp-1-2-3'), &
            'cache trim: a young temporary is kept')

        call write_file(trim(dir)//'/f', payload, 1)
        call set_mtime(trim(dir)//'/f', (now - 500_c_long_long)*1000000000_c_long_long)
        removed = fs_dir_trim_lru(dir, 1500_c_long_long, 300)
        call assert(removed == 0 .and. exists(trim(dir)//'/d'), &
            'cache trim: the stamp limits trimming to once per period')
        call fs_touch_if_older(trim(dir)//'/d', 60)
        removed = fs_dir_trim_lru(dir, 1500_c_long_long, 0)
        call assert(removed == 2, 'cache trim: over the cap again two files go')
        call assert(exists(trim(dir)//'/d'), &
            'cache trim: a touched (read) file outlives older ones')
        call assert(.not. exists(trim(dir)//'/e') .and. &
            .not. exists(trim(dir)//'/f'), &
            'cache trim: untouched older files go first')
        removed = fs_dir_trim_lru(dir, 0_c_long_long, 0)
        call assert(removed == 0 .and. exists(trim(dir)//'/d'), &
            'cache trim: a zero cap disables trimming')

        ! A dead writer's temporary goes even far below the cap.
        call remove_tree(dir)
        call make_dir(dir)
        call write_file(trim(dir)//'/memo', payload, 1)
        call write_file(trim(dir)//'/memo.tmp.AbC123', payload, 1)
        call set_mtime(trim(dir)//'/memo.tmp.AbC123', &
            (now - 7200_c_long_long)*1000000000_c_long_long)
        removed = fs_dir_trim_lru(dir, 1000000_c_long_long, 300)
        call assert(removed == 1 .and. .not. exists(trim(dir)//'/memo.tmp.AbC123') &
            .and. exists(trim(dir)//'/memo'), &
            'cache trim: an old temporary goes below the cap')
        call remove_tree(dir)
    end subroutine test_cache_dir_trim

    logical function exists(path)
        character(len=*), intent(in) :: path

        inquire (file=path, exist=exists)
    end function exists

    subroutine test_scan_cache_keeps_mixed_units()
        !! A cache hit keeps the mixed-unit flag; the regex scanner, which
        !! cannot tell, reports it conservatively.
        type(scan_unit_t), allocatable :: units(:)
        type(scan_unit_t) :: info
        integer :: n_units, ierr
        character(len=512) :: dir
        character(len=80) :: lines(5)

        call make_tmp_path('fo_test_scan_cache_mixed', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src')
        lines = [character(len=80) :: 'module mixed_mod', 'implicit none', &
            'end module mixed_mod', 'subroutine outer_proc()', &
            'end subroutine outer_proc']
        call write_file(trim(dir)//'/src/mixed.f90', lines, 5)
        call scan_dir_cached(dir, units, n_units, ierr)
        call assert(ierr == 0 .and. n_units == 1, 'mixed cache: initial scan')
        if (n_units == 1) call assert(units(1)%has_other_units, &
            'mixed cache: fresh scan flags the mixed file')
        call scan_dir_cached(dir, units, n_units, ierr)
        call assert(ierr == 0 .and. n_units == 1, 'mixed cache: cached scan')
        if (n_units == 1) call assert(units(1)%has_other_units, &
            'mixed cache: cache hit keeps the mixed-unit flag')
        lines(4) = ''
        lines(5) = ''
        call write_file(trim(dir)//'/src/mixed.f90', lines, 5)
        call scan_file_regex(trim(dir)//'/src/mixed.f90', info, ierr)
        call assert(ierr == 0 .and. info%has_other_units, &
            'regex scan: unknown mixing is reported as mixed')
        call remove_tree(dir)
    end subroutine test_scan_cache_keeps_mixed_units

    subroutine test_scan_classifies_test_by_directory()
        ! Classification follows fpm: a unit is a test iff it lives under a test
        ! directory. A library module whose name starts with test_ (e.g.
        ! src/utilities/test_shell_commands.f90) is NOT a test, or it would be
        ! dropped from the library build and break the link.
        type(scan_unit_t) :: unit_info
        integer :: ierr
        character(len=512) :: dir, libpath, testpath
        character(len=80) :: lines(3)

        call make_tmp_path('fo_test_classify', dir, '')
        call remove_tree(dir)
        call make_dir(trim(dir)//'/src/utilities')
        call make_dir(trim(dir)//'/test')

        lines(1) = 'module test_shell_commands'
        lines(2) = 'implicit none'
        lines(3) = 'end module test_shell_commands'
        libpath = trim(dir)//'/src/utilities/test_shell_commands.f90'
        call write_file(trim(libpath), lines, 3)

        lines(1) = 'module test_helper'
        lines(2) = 'implicit none'
        lines(3) = 'end module test_helper'
        testpath = trim(dir)//'/test/test_helper.f90'
        call write_file(trim(testpath), lines, 3)

        call scan_file(trim(libpath), unit_info, ierr)
        call assert(ierr == 0, 'classify: library file scanned')
        call assert(.not. unit_info%is_test, &
            'classify: src test_ module is not a test')

        call scan_file(trim(testpath), unit_info, ierr)
        call assert(ierr == 0, 'classify: test file scanned')
        call assert(unit_info%is_test, &
            'classify: file under test/ is a test')

        call remove_tree(dir)
    end subroutine test_scan_classifies_test_by_directory

    integer function change_directory(path) result(status)
        character(len=*), intent(in) :: path
        character(kind=c_char), allocatable :: c_path(:)
        integer :: i, n

        n = len_trim(path)
        allocate(c_path(n + 1))
        do i = 1, n
            c_path(i) = path(i:i)
        end do
        c_path(n + 1) = c_null_char
        status = int(c_chdir(c_path))
    end function change_directory

    subroutine make_tmp_path(prefix, path, suffix)
        character(len=*), intent(in) :: prefix, suffix
        character(len=*), intent(out) :: path

        integer :: count
        integer, save :: serial = 0

        serial = serial + 1
        call system_clock(count)
        write (path, '(a,a,a,i0,a,i0,a)') '/tmp/', trim(prefix), '-', &
            count, '-', serial, trim(suffix)
    end subroutine make_tmp_path

    subroutine make_dir(path)
        character(len=*), intent(in) :: path

        call fs_make_dir(trim(path))
    end subroutine make_dir

    subroutine remove_tree(path)
        character(len=*), intent(in) :: path

        call fs_remove_tree(trim(path))
    end subroutine remove_tree

end program test_scan
