program test_pins
    !! Raising pins, and testing the users of a library, with real repositories.
    use fo_pins, only: pin_t, pins_find, pin_as_path, repository_name
    use fo_test_harness, only: string_list_t, process_result_t, argv, make_scratch, &
        run_git, read_text, write_text, assert_true, assert_equal_string, &
        assert_equal_integer, assert_contains, assert_process_ok, finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    implicit none
    character(len=*), parameter :: nl = new_line('a')
    character(len=*), parameter :: ONE = '1111111111111111111111111111111111111111'
    character(len=*), parameter :: TWO = '2222222222222222222222222222222222222222'
    character(len=:), allocatable :: driver, scratch
    type(process_result_t) :: result

    call names()
    call finding()
    call resolve_driver(driver)
    call make_scratch('fo-pins', scratch)
    call raising()
    call finish_assertions()

contains

    subroutine names()
        character(len=*), parameter :: WANTED = 'example.org/owner/thing'

        call assert_equal_string(repository_name('https://example.org/owner/thing.git'), &
            WANTED, 'https')
        call assert_equal_string(repository_name('git@example.org:owner/thing.git'), &
            WANTED, 'scp form')
        call assert_equal_string(repository_name('ssh://git@example.org/owner/thing'), &
            WANTED, 'ssh')
        call assert_equal_string(repository_name('https://example.org/owner/thing/'), &
            WANTED, 'slash at the end')
    end subroutine names

    subroutine finding()
        type(pin_t), allocatable :: pins(:)
        character(len=:), allocatable :: text

        call pins_find('[dependencies]'//nl// &
            'a = { git = "https://example.org/o/a.git", rev = "'//ONE//'" }'//nl// &
            '# b = { git = "https://example.org/o/b.git", rev = "'//TWO//'" }'//nl// &
            'c = { git = "https://example.org/o/c.git", tag = "v1" }'//nl// &
            '[dependencies.d]'//nl//'git = "https://example.org/o/d.git"'//nl// &
            'rev = "'//TWO//'"'//nl, pins)
        call assert_equal_integer(size(pins), 2, 'full commits outside comments are pins')
        if (size(pins) == 2) then
            call assert_equal_string(pins(1)%url, 'https://example.org/o/a.git', 'first address')
            call assert_equal_string(pins(1)%revision, ONE, 'first commit')
            call assert_equal_string(pins(2)%url, 'https://example.org/o/d.git', 'second address')
        end if
        call pins_find('FetchContent_Declare(a GIT_REPOSITORY https://example.org/o/a.git'//nl// &
            '    GIT_TAG '//ONE//')'//nl, pins)
        call assert_equal_integer(size(pins), 1, 'CMake pin')

        text = 'a = { git = "https://example.org/o/a.git", rev = "'//ONE//'" }'//nl// &
            'c = { git = "https://example.org/o/c.git", rev = "'//TWO//'" }'//nl
        call assert_equal_string(pin_as_path(text, 'example.org/o/c', '/here'), &
            text(:index(text, 'c = {') + 4)//' path = "/here" }'//nl, 'one dependency as path')
    end subroutine finding

    subroutine raising()
        character(len=:), allocatable :: first, second, third, manifest

        call library('1')
        call commit('lib', first)
        call write_text(scratch//'/owner/user/fpm.toml', 'name = "user"'//nl// &
            '[dependencies]'//nl//'lib = { git = "file://'//scratch//'/owner/lib", rev = "'// &
            first//'" }'//nl)
        ! The test records the value it saw, so a stale checkout shows.
        call write_text(scratch//'/owner/user/test/check_lib.f90', 'program check_lib'//nl// &
            '    use lib, only: answer'//nl//'    implicit none'//nl//'    integer :: unit'//nl// &
            '    open (newunit=unit, file="'//scratch//'/seen")'//nl// &
            '    write (unit, "(i0)") answer'//nl//'    close (unit)'//nl// &
            '    if (answer > 2) error stop 1'//nl//'end program check_lib'//nl)
        call commit('user', second)
        call remote('user')
        call remote('lib')

        ! The user comes first on the command line and has to wait for nothing.
        call fo('user', argv('update', '--pins', '--then', 'git commit -qam raised'))
        call assert_process_ok(result, 'nothing to raise')
        call assert_contains(result%stdout, 'nothing to raise', 'said so')

        call library('2')
        call commit('lib', second)
        call fo('user', argv('update', '--pins', '--then', 'git commit -qam raised'))
        call assert_process_ok(result, 'raise a pin')
        manifest = read_text(scratch//'/owner/user/fpm.toml')
        call assert_contains(manifest, second, 'new commit pinned')
        call assert_true(index(manifest, first) == 0, 'old commit gone')
        call assert_equal_string(read_text(scratch//'/seen'), '2'//nl, 'tested with the new library')
        call assert_equal_string(changes('user'), '', '--then ran')

        call library('3')
        call fo('lib', argv('test', '--users', '../user'))
        call assert_true(result%exit_code /= 0, 'users fail before the library lands')
        call assert_contains(result%stderr, 'these users fail', 'the user is named')
        call assert_equal_string(read_text(scratch//'/seen'), '3'//nl, 'user saw the uncommitted library')
        call assert_equal_string(changes('user'), '', 'the working copy of the user is untouched')

        call commit('lib', third)
        call fo('.', argv('update', '--pins', '--then', 'git commit -qam raised', 'user', 'lib'))
        call assert_true(result%exit_code /= 0, 'failing tests stop')
        call assert_true(index(result%stdout, 'owner/lib') > 0 .and. index(result%stdout, &
            'owner/lib') < index(result%stdout, 'owner/user'), 'library before its user')
        call assert_true(len(changes('user')) > 0, 'nothing committed after a failure')
        call fo('user', argv('update', '--pins', '--then', 'git commit -qam raised'))
        call assert_true(result%exit_code /= 0, 'pins that never passed are tested again')
        call write_text(scratch//'/owner/user/test/check_lib.f90', 'program check_lib'//nl// &
            '    use lib, only: answer'//nl//'    implicit none'//nl// &
            '    if (answer /= 3) error stop 1'//nl//'end program check_lib'//nl)
        call fo('user', argv('update', '--pins', '--then', 'git commit -qam raised'))
        call assert_process_ok(result, 'continues after the user was adapted')
        call assert_equal_string(changes('user'), '', 'committed with the adaptation')
    end subroutine raising

    subroutine library(answer)
        character(len=*), intent(in) :: answer

        call write_text(scratch//'/owner/lib/fpm.toml', 'name = "lib"'//nl)
        call write_text(scratch//'/owner/lib/src/lib.f90', 'module lib'//nl// &
            '    implicit none'//nl//'    integer, parameter :: answer = '//answer//nl// &
            'end module lib'//nl)
        call write_text(scratch//'/owner/lib/test/check_self.f90', 'program check_self'//nl// &
            '    use lib, only: answer'//nl//'    implicit none'//nl// &
            '    if (answer < 1) error stop 1'//nl//'end program check_self'//nl)
    end subroutine library

    subroutine commit(name, revision)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: revision

        call git(name, [character(len=16) :: 'init', '-q'])
        call git(name, [character(len=16) :: 'add', '.'])
        call git(name, [character(len=16) :: 'commit', '-qm', 'state'])
        call git(name, [character(len=16) :: 'rev-parse', 'HEAD'], revision)
        revision = revision(:40)
    end subroutine commit

    subroutine remote(name)
        character(len=*), intent(in) :: name

        call git(name, [character(len=1024) :: 'remote', 'add', 'origin', &
            'file://'//scratch//'/owner/'//name])
    end subroutine remote

    function changes(name) result(text)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: text

        call git(name, [character(len=16) :: 'status', '--porcelain', '-uno'], text)
    end function changes

    subroutine git(name, words, output)
        character(len=*), intent(in) :: name, words(:)
        character(len=:), allocatable, intent(out), optional :: output
        character(len=:), allocatable :: text
        integer :: status

        call run_git(scratch//'/owner/'//name, words, status, text)
        call assert_equal_integer(status, 0, 'git '//trim(words(1))//' in '//name)
        if (present(output)) output = text
    end subroutine git

    subroutine fo(name, arguments)
        character(len=*), intent(in) :: name
        type(string_list_t), intent(in) :: arguments

        call run_fo(driver, arguments, scratch//'/owner/'//name, scratch//'/cache', result, &
            timeout_ms=60000)
    end subroutine fo

end program test_pins
