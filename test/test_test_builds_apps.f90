program test_test_builds_apps
    !! A test that runs the project's own app runs the app of the current
    !! sources: plain `fo test` builds the apps too, also after an app edit.
    !! A recorded PASS is not reused after an edit of a library source the app
    !! links, while an edit that neither the app nor a test reaches reruns
    !! only the tests that use it.
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_text, remove_tree
    use fo_test_harness, only: assert_process_ok, finish_assertions, read_text
    use fo_test_harness, only: assert_true, assert_equal_integer
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none

    character(len=*), parameter :: nl = new_line('a')
    character(:), allocatable :: driver, scratch, project
    type(process_result_t) :: result
    type(string_list_t) :: arguments

    call resolve_driver(driver)
    call make_scratch('fo-test-apps', scratch)
    project = join_path(scratch, 'project')
    call write_text(join_path(project, 'fpm.toml'), 'name = "greeter"'//nl)
    call write_text(join_path(project, 'test/test_greet.f90'), &
        'program test_greet'//nl// &
        '    implicit none'//nl// &
        '    character(len=16) :: got, want'//nl// &
        '    integer :: u, status'//nl// &
        '    call execute_command_line("'//project//'/build/fo/app/greet > '// &
        project//'/got.txt", exitstat=status)'//nl// &
        '    if (status /= 0) error stop "the app did not run"'//nl// &
        '    open (newunit=u, file="'//project//'/got.txt")'//nl// &
        '    read (u, "(a)") got'//nl// &
        '    close (u)'//nl// &
        '    open (newunit=u, file="'//project//'/want.txt")'//nl// &
        '    read (u, "(a)") want'//nl// &
        '    close (u)'//nl// &
        '    if (got /= want) error stop "the app is stale"'//nl// &
        'end program test_greet'//nl)

    call greeting('first')
    call run_test('the test runs the app built by fo test')
    call greeting('second')
    call run_test('the test runs the app rebuilt after its edit')
    call check_reuse()

    call remove_tree(scratch)
    call finish_assertions()
    write (*, '(a)') 'test-builds-apps: fo test runs current apps'

contains

    subroutine greeting(word)
        character(len=*), intent(in) :: word

        call write_text(join_path(project, 'app/greet.f90'), &
            'program greet'//nl//'    print "(a)", "'//word//'"'//nl// &
            'end program greet'//nl)
        call write_text(join_path(project, 'want.txt'), word//nl)
    end subroutine greeting

    subroutine run_test(what)
        character(len=*), intent(in) :: what

        arguments = string_list_t()
        call list_add(arguments, 'test')
        call list_add(arguments, 'test_greet')
        call run_fo(driver, arguments, project, join_path(scratch, 'cache'), result, &
            timeout_ms=300000)
        call assert_process_ok(result, what)
    end subroutine run_test

    subroutine check_reuse()
        !! The app prints a word from a library module. test_word compares it
        !! with want.txt, test_other uses an unrelated module; both append a
        !! line per run to their marker file.
        character(:), allocatable :: reuse
        type(string_list_t) :: env

        reuse = join_path(scratch, 'reuse')
        call list_add(env, 'FO_TEST_RERUN=0')
        call write_text(join_path(reuse, 'fpm.toml'), 'name = "worded"'//nl)
        call write_text(join_path(reuse, 'app/say.f90'), &
            'program say'//nl//'    use word_mod, only: word'//nl// &
            '    print "(a)", word'//nl//'end program say'//nl)
        call write_text(join_path(reuse, 'src/other_mod.f90'), &
            'module other_mod'//nl//'    integer, parameter :: n = 1'//nl// &
            'end module other_mod'//nl)
        call write_text(join_path(reuse, 'test/test_word.f90'), &
            'program test_word'//nl//'    implicit none'//nl// &
            '    character(len=16) :: got, want'//nl//'    integer :: u, status'//nl// &
            marker('test_word')// &
            '    call execute_command_line("'//reuse//'/build/fo/app/say > '// &
            reuse//'/got.txt", exitstat=status)'//nl// &
            '    if (status /= 0) error stop "the app did not run"'//nl// &
            '    open (newunit=u, file="'//reuse//'/got.txt")'//nl// &
            '    read (u, "(a)") got'//nl//'    close (u)'//nl// &
            '    open (newunit=u, file="'//reuse//'/want.txt")'//nl// &
            '    read (u, "(a)") want'//nl//'    close (u)'//nl// &
            '    if (got /= want) error stop "the app prints another word"'//nl// &
            'end program test_word'//nl)
        call write_text(join_path(reuse, 'test/test_other.f90'), &
            'program test_other'//nl//'    use other_mod, only: n'//nl// &
            '    implicit none'//nl//'    integer :: u'//nl// &
            marker('test_other')//'    if (n < 0) error stop "negative"'//nl// &
            'end program test_other'//nl)
        call write_word('first')
        call write_text(join_path(reuse, 'want.txt'), 'first'//nl)

        call run_reuse(env, reuse)
        call assert_process_ok(result, 'both tests pass')
        call assert_equal_integer(runs('test_word'), 1, 'test_word ran')
        call assert_equal_integer(runs('test_other'), 1, 'test_other ran')

        call write_text(join_path(reuse, 'src/other_mod.f90'), &
            'module other_mod'//nl//'    integer, parameter :: n = 2'//nl// &
            'end module other_mod'//nl)
        call run_reuse(env, reuse)
        call assert_process_ok(result, 'the unrelated edit passes')
        call assert_equal_integer(runs('test_other'), 2, &
            'the test using the edited module reruns')
        call assert_equal_integer(runs('test_word'), 1, &
            'the test the edit does not reach is reused')

        call write_word('second')
        call run_reuse(env, reuse)
        call assert_true(result%exit_code /= 0, &
            'an edit of a source of the app fails the test that runs it: '// &
            result%stdout//result%stderr)
        call assert_true(runs('test_word') > 1, &
            'the test running the app reruns after an edit of its source')
    end subroutine check_reuse

    function marker(name) result(text)
        character(len=*), intent(in) :: name
        character(:), allocatable :: text

        text = '    open (newunit=u, file="'//join_path(scratch, name//'.runs')// &
            '", position="append")'//nl//'    write (u, "(a)") "run"'//nl// &
            '    close (u)'//nl
    end function marker

    subroutine write_word(word)
        character(len=*), intent(in) :: word

        call write_text(join_path(scratch, 'reuse/src/word_mod.f90'), &
            'module word_mod'//nl//'    implicit none'//nl// &
            '    character(len=*), parameter :: word = "'//word//'"'//nl// &
            'end module word_mod'//nl)
    end subroutine write_word

    subroutine run_reuse(env, dir)
        type(string_list_t), intent(in) :: env
        character(len=*), intent(in) :: dir

        arguments = string_list_t()
        call list_add(arguments, 'test')
        call run_fo(driver, arguments, dir, join_path(scratch, 'cache'), result, &
            env, timeout_ms=300000)
    end subroutine run_reuse

    integer function runs(name)
        character(len=*), intent(in) :: name
        character(:), allocatable :: text
        integer :: k

        text = read_text(join_path(scratch, name//'.runs'))
        runs = 0
        do k = 1, len(text) - 2
            if (text(k:k + 2) == 'run') runs = runs + 1
        end do
    end function runs
end program test_test_builds_apps
