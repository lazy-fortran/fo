program test_lint
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_lint, only: lint_finding_t, lint_file, lint_files, lint_dir
    use fo_util, only: make_tmpfile, delete_tmpfile
    use fo_fs, only: fs_make_dir, fs_remove_tree
    implicit none

    integer :: n_pass, n_fail

    n_pass = 0
    n_fail = 0

    call test_symbol_used_after_prefixed_occurrence()
    call test_kind_suffix_counts_as_use()
    call test_use_prefixed_symbol_assignment_counts_as_use()
    call test_unused_import_still_reported()
    call test_operator_import_usage()
    call test_intrinsic_operator_between_operands()
    call test_symbol_used_only_in_include()
    call test_symbol_used_only_in_cpp_include_macro()
    call test_symbol_used_only_in_nested_include()
    call test_lint_dir_skips_nested_build_tree()
    call test_lint_dir_skips_skbuild_tree()
    call test_lint_dir_skips_cmake_generated_sources()
    call test_lint_files_checks_only_selected_sources()
    call test_import_used_late_in_large_submodule()

    write (output_unit, '(a,i0,a,i0,a)') 'lint: ', n_pass, ' pass, ', n_fail, ' fail'
    if (n_fail > 0) stop 1

contains

    subroutine test_lint_files_checks_only_selected_sources()
        type(lint_finding_t), allocatable :: findings(:)
        character(len=512) :: selected(1), dir, clean_file, legacy_file
        integer :: n_findings, u

        dir = '/tmp/fo_lint_selected_sources'
        clean_file = trim(dir)//'/clean.f90'
        legacy_file = trim(dir)//'/legacy.f90'
        call fs_remove_tree(dir)
        call fs_make_dir(dir)
        open (newunit=u, file=clean_file, status='replace')
        write (u, '(a)') 'module clean'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'end module clean'
        close (u)
        open (newunit=u, file=legacy_file, status='replace')
        write (u, '(a)') 'module legacy'
        write (u, '(a)') 'use constants, only: unused_name'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'private'
        write (u, '(a)') 'integer :: i'
        write (u, '(a)') 'end module legacy'
        close (u)

        selected(1) = clean_file
        call lint_files(dir, selected, 1, findings, n_findings)
        call assert(n_findings == 0, &
            'selected lint ignores unused imports in unchanged sources')

        selected(1) = legacy_file
        call lint_files(dir, selected, 1, findings, n_findings)
        call assert(n_findings == 1, &
            'selected lint still reports unused imports in changed sources')
        call fs_remove_tree(dir)
    end subroutine test_lint_files_checks_only_selected_sources

    subroutine test_import_used_late_in_large_submodule()
        ! A module plus its submodules may exceed the initial scan buffer; an
        ! import used only past that point must still count as used.
        type(lint_finding_t), allocatable :: findings(:)
        character(len=512) :: selected(1), dir, parent_file, child_file
        integer :: n_findings, u, i

        dir = '/tmp/fo_lint_large_submodule'
        parent_file = trim(dir)//'/parent.f90'
        child_file = trim(dir)//'/parent_child.f90'
        call fs_remove_tree(dir)
        call fs_make_dir(dir)
        open (newunit=u, file=parent_file, status='replace')
        write (u, '(a)') 'module parent'
        write (u, '(a)') 'use constants, only: late_symbol'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'private'
        write (u, '(a)') 'interface'
        write (u, '(a)') 'module subroutine s()'
        write (u, '(a)') 'end subroutine s'
        write (u, '(a)') 'end interface'
        write (u, '(a)') 'end module parent'
        close (u)
        open (newunit=u, file=child_file, status='replace')
        write (u, '(a)') 'submodule (parent) parent_child'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'module subroutine s()'
        do i = 1, 70000
            write (u, '(a)') '! filler'
        end do
        write (u, '(a)') 'print *, late_symbol'
        write (u, '(a)') 'end subroutine s'
        write (u, '(a)') 'end submodule parent_child'
        close (u)

        selected(1) = parent_file
        call lint_files(dir, selected, 1, findings, n_findings)
        call assert(n_findings == 0, &
            'import used only late in a large submodule is not flagged unused')
        call fs_remove_tree(dir)
    end subroutine test_import_used_late_in_large_submodule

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

    subroutine test_symbol_used_after_prefixed_occurrence()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(8)

        lines(1) = 'module m'
        lines(2) = 'private'
        lines(3) = 'contains'
        lines(4) = 'function wrapper_lambda_over_b_squared(phi)'
        lines(5) = 'use fieldline_integrands, only: lambda_over_b_squared'
        lines(6) = 'wrapper_lambda_over_b_squared = lambda_over_b_squared(phi)'
        lines(7) = 'end function wrapper_lambda_over_b_squared'
        lines(8) = 'end module m'

        call lint_lines('fo_lint_prefixed_use', lines, 8, findings, n_findings)

        call assert(n_findings == 0, &
            'lint accepts symbol used after prefixed occurrence on same line')
    end subroutine test_symbol_used_after_prefixed_occurrence

    subroutine test_kind_suffix_counts_as_use()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(6)

        lines(1) = 'module m'
        lines(2) = 'use constants, only: dp'
        lines(3) = 'implicit none'
        lines(4) = 'private'
        lines(5) = 'real(dp), parameter :: x = 1.0_dp'
        lines(6) = 'end module m'

        call lint_lines('fo_lint_kind_suffix', lines, 6, findings, n_findings)

        call assert(n_findings == 0, 'lint counts kind suffix use as symbol use')
    end subroutine test_kind_suffix_counts_as_use

    subroutine test_use_prefixed_symbol_assignment_counts_as_use()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(8)

        lines(1) = 'module m'
        lines(2) = 'private'
        lines(3) = 'contains'
        lines(4) = 'subroutine s()'
        lines(5) = 'use boozer_coordinates_mod, only: use_b_r'
        lines(6) = 'use_b_r = .true.'
        lines(7) = 'end subroutine s'
        lines(8) = 'end module m'

        call lint_lines('fo_lint_use_prefix_assignment', lines, 8, findings, n_findings)

        call assert(n_findings == 0, &
            'lint accepts imported names that start with use')
    end subroutine test_use_prefixed_symbol_assignment_counts_as_use

    subroutine test_unused_import_still_reported()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(6)

        lines(1) = 'module m'
        lines(2) = 'use constants, only: dp'
        lines(3) = 'implicit none'
        lines(4) = 'private'
        lines(5) = 'integer :: i'
        lines(6) = 'end module m'

        call lint_lines('fo_lint_unused_import', lines, 6, findings, n_findings)

        call assert(n_findings == 1, 'lint still reports a genuinely unused import')
        if (n_findings == 1) then
            call assert(trim(findings(1)%symbol) == 'dp', &
                'unused import finding names the imported symbol')
        end if
    end subroutine test_unused_import_still_reported

    subroutine test_operator_import_usage()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(10)

        lines(1) = 'module m'
        lines(2) = 'use ops, only: operator(.in.), operator(==), operator(.unused.)'
        lines(3) = 'implicit none'
        lines(4) = 'private'
        lines(5) = 'contains'
        lines(6) = 'logical function matches(x, y, values)'
        lines(7) = 'integer :: x, y, values(:)'
        lines(8) = 'matches = x .in. values .and. x == y'
        lines(9) = 'end function matches'
        lines(10) = 'end module m'

        call lint_lines('fo_lint_operator_import', lines, 10, findings, n_findings)

        call assert(n_findings == 1, 'lint recognizes used imported operators')
        if (n_findings == 1) call assert( &
            trim(findings(1)%symbol) == 'operator(.unused.)', &
            'lint reports only the unused imported operator')
    end subroutine test_operator_import_usage

    subroutine test_intrinsic_operator_between_operands()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings
        character(len=1024) :: lines(8)

        lines(1) = 'module m'
        lines(2) = 'use ops, only: operator(*)'
        lines(3) = 'implicit none'
        lines(4) = 'contains'
        lines(5) = 'integer function product(x, y)'
        lines(6) = 'integer :: x, y'
        lines(7) = 'product = x*y'
        lines(8) = 'end function product'

        call lint_lines('fo_lint_intrinsic_operator', lines, 8, findings, n_findings)

        call assert(n_findings == 0, &
            'lint recognizes an imported intrinsic operator between operands')
    end subroutine test_intrinsic_operator_between_operands

    subroutine test_symbol_used_only_in_include()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u, slash
        character(len=512) :: main_path, inc_path, inc_base

        call make_tmpfile('fo_lint_incmain', main_path)
        call make_tmpfile('fo_lint_incfrag', inc_path)
        slash = index(trim(inc_path), '/', back=.true.)
        inc_base = inc_path(slash + 1:)

        open (newunit=u, file=trim(inc_path), status='replace')
        write (u, '(a)') '    b = detect_backend(project_dir)'
        close (u)

        open (newunit=u, file=trim(main_path), status='replace')
        write (u, '(a)') 'module m'
        write (u, '(a)') '    use fo_build_backend, only: backend_t, detect_backend'
        write (u, '(a)') '    private'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine s(project_dir)'
        write (u, '(a)') '        character(len=*), intent(in) :: project_dir'
        write (u, '(a)') '        type(backend_t) :: b'
        write (u, '(a)') "        include '"//trim(inc_base)//"'"
        write (u, '(a)') '    end subroutine s'
        write (u, '(a)') 'end module m'
        close (u)

        n_findings = 0
        call lint_file(trim(main_path), findings, n_findings)
        call delete_tmpfile(main_path)
        call delete_tmpfile(inc_path)

        call assert(n_findings == 0, &
            'import used only inside an included file is not flagged unused')
    end subroutine test_symbol_used_only_in_include

    subroutine test_symbol_used_only_in_cpp_include_macro()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u
        character(len=512) :: root, main_path, inc_path

        call make_tmpfile('fo_lint_cpp_include', root)
        main_path = trim(root)//'/src/base/m.F90'
        inc_path = trim(root)//'/src/defines.FPP'
        call fs_make_dir(trim(root)//'/src/base')

        open (newunit=u, file=trim(inc_path), status='replace')
        write (u, '(a)') '#define SWRITE IF(MPIRoot) WRITE'
        close (u)

        open (newunit=u, file=trim(main_path), status='replace')
        write (u, '(a)') 'module m'
        write (u, '(a)') '    use globals, only: MPIRoot'
        write (u, '(a)') '    private'
        write (u, '(a)') '#include "defines.FPP"'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine s()'
        write (u, '(a)') '        SWRITE(*, *) "hello"'
        write (u, '(a)') '    end subroutine s'
        write (u, '(a)') 'end module m'
        close (u)

        n_findings = 0
        call lint_file(trim(main_path), findings, n_findings)
        call fs_remove_tree(root)

        call assert(n_findings == 0, &
            'import used by a macro in a C-preprocessor include is not flagged')
    end subroutine test_symbol_used_only_in_cpp_include_macro

    subroutine test_symbol_used_only_in_nested_include()
        !! main includes frag1, frag1 includes frag2, and the import is used only
        !! in frag2. Include expansion must be transitive to see it.
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u, slash
        character(len=512) :: main_path, f1_path, f2_path, f1_base, f2_base

        call make_tmpfile('fo_lint_nmain', main_path)
        call make_tmpfile('fo_lint_nfrag1', f1_path)
        call make_tmpfile('fo_lint_nfrag2', f2_path)
        slash = index(trim(f1_path), '/', back=.true.)
        f1_base = f1_path(slash + 1:)
        slash = index(trim(f2_path), '/', back=.true.)
        f2_base = f2_path(slash + 1:)

        open (newunit=u, file=trim(f2_path), status='replace')
        write (u, '(a)') '    b = detect_backend(project_dir)'
        close (u)

        open (newunit=u, file=trim(f1_path), status='replace')
        write (u, '(a)') "        include '"//trim(f2_base)//"'"
        close (u)

        open (newunit=u, file=trim(main_path), status='replace')
        write (u, '(a)') 'module m'
        write (u, '(a)') '    use fo_build_backend, only: backend_t, detect_backend'
        write (u, '(a)') '    private'
        write (u, '(a)') 'contains'
        write (u, '(a)') '    subroutine s(project_dir)'
        write (u, '(a)') '        character(len=*), intent(in) :: project_dir'
        write (u, '(a)') '        type(backend_t) :: b'
        write (u, '(a)') "        include '"//trim(f1_base)//"'"
        write (u, '(a)') '    end subroutine s'
        write (u, '(a)') 'end module m'
        close (u)

        n_findings = 0
        call lint_file(trim(main_path), findings, n_findings)
        call delete_tmpfile(main_path)
        call delete_tmpfile(f1_path)
        call delete_tmpfile(f2_path)

        call assert(n_findings == 0, &
            'import used only in a transitively included file is not flagged')
    end subroutine test_symbol_used_only_in_nested_include

    subroutine test_lint_dir_skips_nested_build_tree()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u
        character(len=512) :: root, src_dir, build_dir

        call make_tmpfile('fo_lint_nested_build', root)
        src_dir = trim(root)//'/src'
        build_dir = trim(root)//'/pkg/build/generated'
        call fs_make_dir(src_dir)
        call fs_make_dir(build_dir)

        open (newunit=u, file=trim(src_dir)//'/m.f90', status='replace')
        write (u, '(a)') 'module m'
        write (u, '(a)') '    use constants, only: dp'
        write (u, '(a)') '    private'
        write (u, '(a)') '    real(dp) :: x'
        write (u, '(a)') 'end module m'
        close (u)

        open (newunit=u, file=trim(build_dir)//'/generated.f90', status='replace')
        write (u, '(a)') 'module generated'
        write (u, '(a)') '    use constants, only: unused'
        write (u, '(a)') '    private'
        write (u, '(a)') 'end module generated'
        close (u)

        n_findings = 0
        call lint_dir(trim(root), findings, n_findings)
        call fs_remove_tree(root)

        call assert(n_findings == 0, &
            'lint_dir skips nested build trees')
    end subroutine test_lint_dir_skips_nested_build_tree

    subroutine test_lint_dir_skips_skbuild_tree()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u
        character(len=512) :: root, generated_dir

        call make_tmpfile('fo_lint_skbuild', root)
        generated_dir = trim(root)//'/_skbuild/linux/src'
        call fs_make_dir(generated_dir)

        open (newunit=u, file=trim(generated_dir)//'/generated.f90', &
            status='replace')
        write (u, '(a)') 'module generated'
        write (u, '(a)') '    use constants, only: unused'
        write (u, '(a)') '    private'
        write (u, '(a)') 'end module generated'
        close (u)

        n_findings = 0
        call lint_dir(trim(root), findings, n_findings)
        call fs_remove_tree(root)

        call assert(n_findings == 0, 'lint_dir skips _skbuild trees')
    end subroutine test_lint_dir_skips_skbuild_tree

    subroutine test_lint_dir_skips_cmake_generated_sources()
        type(lint_finding_t), allocatable :: findings(:)
        integer :: n_findings, u
        character(len=512) :: root, src_dir, cmake_dir

        call make_tmpfile('fo_lint_cmake_generated', root)
        src_dir = trim(root)//'/src'
        cmake_dir = trim(root)//'/pybuild/CMakeFiles/target.dir/src'
        call fs_make_dir(src_dir)
        call fs_make_dir(cmake_dir)

        open (newunit=u, file=trim(src_dir)//'/m.f90', status='replace')
        write (u, '(a)') 'module m'
        write (u, '(a)') '    use constants, only: dp'
        write (u, '(a)') '    private'
        write (u, '(a)') '    real(dp) :: x'
        write (u, '(a)') 'end module m'
        close (u)

        open (newunit=u, file=trim(cmake_dir)//'/m.F90-pp.f90', &
            status='replace')
        write (u, '(a)') 'module generated'
        write (u, '(a)') '    use constants, only: unused'
        write (u, '(a)') '    private'
        write (u, '(a)') 'end module generated'
        close (u)

        n_findings = 0
        call lint_dir(trim(root), findings, n_findings)
        call fs_remove_tree(root)

        call assert(n_findings == 0, &
            'lint_dir skips CMake generated sources')
    end subroutine test_lint_dir_skips_cmake_generated_sources

    subroutine lint_lines(prefix, lines, n_lines, findings, n_findings)
        character(len=*), intent(in) :: prefix
        character(len=1024), intent(in) :: lines(:)
        integer, intent(in) :: n_lines
        type(lint_finding_t), allocatable, intent(out) :: findings(:)
        integer, intent(out) :: n_findings

        character(len=512) :: path
        integer :: u, i

        call make_tmpfile(prefix, path)
        open (newunit=u, file=trim(path), status='replace')
        do i = 1, n_lines
            write (u, '(a)') trim(lines(i))
        end do
        close (u)

        n_findings = 0
        call lint_file(trim(path), findings, n_findings)
        call delete_tmpfile(path)
    end subroutine lint_lines
end program test_lint
