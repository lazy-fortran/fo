program test_lto_archive_cli
    !! A program links against a library compiled for link-time optimisation:
    !! the archive's index names the library's procedures, which only GCC's
    !! plugin can read from such objects. The linker is GNU ld, because mold
    !! does without the index. Skipped without gcc-ar, so with Apple's tools.
    use fo_test_harness, only: process_result_t, string_list_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_lines, remove_tree
    use fo_test_harness, only: assert_process_ok, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(:), allocatable :: driver, scratch
    type(string_list_t) :: arguments, env
    type(process_result_t) :: result
    integer :: probe

    call execute_command_line('command -v gcc-ar >/dev/null 2>&1', exitstat=probe)
    if (probe /= 0) then
        write (*, '(a)') 'lto-archive-cli: gcc-ar not installed, skipped'
        stop
    end if
    call resolve_driver(driver)
    call make_scratch('fo-lto-archive-cli', scratch)
    call write_lines(join_path(scratch, 'CMakeLists.txt'), [character(len=80) :: &
        'cmake_minimum_required(VERSION 3.20)', 'project(optimised LANGUAGES Fortran)', &
        'add_library(answer STATIC src/answer.f90)', &
        'set_target_properties(answer PROPERTIES INTERPROCEDURAL_OPTIMIZATION ON)', &
        'target_link_options(answer INTERFACE -fuse-ld=bfd)', &
        'add_executable(show app/show.f90)', 'target_link_libraries(show answer)', &
        'enable_testing()', 'add_test(NAME show COMMAND show)', &
        'set_tests_properties(show PROPERTIES PASS_REGULAR_EXPRESSION "^91")'])
    call write_lines(join_path(scratch, 'src/answer.f90'), [character(len=48) :: &
        'module answer', 'implicit none', 'contains', &
        'integer function sum_to(n)', 'integer, intent(in) :: n', &
        'sum_to = n*(n + 1)/2', 'end function', 'end module'])
    call write_lines(join_path(scratch, 'app/show.f90'), [character(len=48) :: &
        'program show', 'use answer, only: sum_to', 'implicit none', &
        "print '(i0)', sum_to(13)", 'end program'])

    call list_add(env, 'FO_JOBS=2')
    call list_add(arguments, 'test')
    call list_add(arguments, '--all')
    call run_fo(driver, arguments, scratch, join_path(scratch, 'cache'), result, env, 240000)
    call assert_process_ok(result, 'a program with an optimised library links')
    call remove_tree(scratch)
    call finish_assertions()
end program test_lto_archive_cli
