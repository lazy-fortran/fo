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
    call following()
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

        ! A Makefile names the repository beside its own by NAME_COMMIT.
        call write_text(scratch//'/owner/maker/Makefile', 'LIB_COMMIT := '//first//nl)
        call commit('maker', third)
        call remote('maker')
        call fo('maker', argv('update', '--pins', '--working', '--test', 'false'))
        call assert_true(result%exit_code /= 0, 'a project that fails anyway is reported')
        call assert_equal_string(read_text(scratch//'/owner/maker/Makefile'), 'LIB_COMMIT := '//first//nl, &
            'and keeps its pins')
        call fo('maker', argv('update', '--pins', '--working', '--test', 'grep -q '//second//' Makefile'))
        call assert_process_ok(result, 'pin in a Makefile')
        call assert_equal_string(read_text(scratch//'/owner/maker/Makefile'), 'LIB_COMMIT := '//second//nl, &
            'raised in the Makefile')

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

    subroutine following()
        !! `raise-pins = true`, with two libraries `lib` and `other`.
        character(len=*), parameter :: UNEDITED = '# kept as it is'
        character(len=:), allocatable :: lib_old, lib_new, other_old, other_new, revision
        character(len=:), allocatable :: manifest, second_manifest, program_text

        call make_scratch('fo-pins-follow', scratch)
        call library('1')
        call commit('lib', lib_old)
        call remote('lib')
        call other_library('1')
        call commit('other', other_old)
        program_text = 'module user'//nl//'    use lib, only: answer'//nl// &
            '    use other, only: number'//nl//'    implicit none'//nl// &
            '    integer, parameter :: total = answer + number'//nl//'end module user'//nl
        call write_text(scratch//'/owner/user/src/user.f90', program_text)
        ! Another manifest with a commit of its own.
        call library('1 + 0')
        call commit('lib', revision)
        call write_text(scratch//'/owner/user/tool/fpm.toml', 'name = "tool"'//nl// &
            '[dependencies]'//nl//pin('lib', lib_old))
        call write_text(scratch//'/owner/user/fpm.toml', user_manifest('false', revision, other_old))
        lib_old = revision
        call commit('user', revision)
        call remote('user')
        second_manifest = read_text(scratch//'/owner/user/tool/fpm.toml')

        call library('2')
        call commit('lib', lib_new)
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build without the setting')
        call assert_contains(read_text(scratch//'/owner/user/fpm.toml'), lib_old, 'no setting, no raise')

        call write_text(scratch//'/owner/user/fpm.toml', user_manifest('true', lib_old, other_old)//UNEDITED//nl)
        call fo('user', argv('build', '--locked'), 'FO_LOCKED=0')
        call assert_contains(read_text(scratch//'/owner/user/fpm.toml'), lib_old, '--locked keeps the pin')
        call fo('user', argv('build'), 'FO_LOCKED=1')
        call assert_contains(read_text(scratch//'/owner/user/fpm.toml'), lib_old, 'FO_LOCKED keeps the pin')
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build that raises')
        call assert_contains(result%stderr, 'raised in fpm.toml: lib '//lib_old(:8)//' -> '//lib_new(:8), &
            'the raise is reported')
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), &
            user_manifest('true', lib_new, other_old)//UNEDITED//nl, 'only the commit changed')

        ! `answer` is gone from lib, while other can be raised.
        second_manifest = read_text(scratch//'/owner/user/tool/fpm.toml')
        lib_old = lib_new
        call write_text(scratch//'/owner/lib/src/lib.f90', 'module lib'//nl//'    implicit none'//nl// &
            '    integer, parameter :: reply = 3'//nl//'end module lib'//nl)
        call write_text(scratch//'/owner/lib/test/check_self.f90', 'program check_self'//nl// &
            '    implicit none'//nl//'end program check_self'//nl)
        call commit('lib', lib_new)
        call other_library('2')
        call commit('other', other_new)
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build within the pause')
        call assert_contains(read_text(scratch//'/owner/user/fpm.toml'), other_old, 'no look within the pause')
        call end_pause()
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build although lib is broken')
        manifest = user_manifest('true', lib_old, other_new)//UNEDITED//nl
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), manifest, &
            'other raised, lib put back')
        call assert_equal_string(read_text(scratch//'/owner/user/tool/fpm.toml'), second_manifest, &
            'the other manifest has its own commit again')
        call assert_contains(result%stderr, 'other '//other_old(:8)//' -> '//other_new(:8), 'other is reported')
        call assert_contains(result%stderr, 'lib stays at '//lib_old(:8)//', '//lib_new(:8)// &
            ' breaks the build: ', 'lib is reported')
        call assert_contains(result%stderr, 'answer', 'with the first error')
        call end_pause()
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build after a failed raise')
        call assert_contains(result%stderr, 'breaks the build: as before', 'the failure is remembered')

        call fo('user', argv('update', '--pins', '--working'))
        call assert_process_ok(result, 'raise what passes')
        call assert_contains(result%stdout, 'broken lib '//lib_old//' '//lib_new, 'lib is named')
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), manifest, 'and put back')
        call fo('user', argv('update', '--pins', '--working', '--broken', lib_new))
        call assert_contains(result%stdout, 'nothing to raise', 'a known failure is not tried')

        ! A break that only a test program shows has its message in fo's log.
        call write_text(scratch//'/owner/user/src/user.f90', 'module user'//nl//'    implicit none'//nl// &
            'end module user'//nl)
        call write_text(scratch//'/owner/user/test/check_user.f90', 'program check_user'//nl// &
            '    use lib, only: answer'//nl//'    implicit none'//nl//'end program check_user'//nl)
        call fo('user', argv('update', '--pins', '--working'))
        call assert_contains(result%stdout, 'broken lib '//lib_old//' '//lib_new//' test/check_user.f90:2', &
            'the place in the test program')
        call assert_contains(result%stdout, 'Symbol', 'and the message of the compiler')
        call write_text(scratch//'/owner/user/src/user.f90', program_text)
        call write_text(scratch//'/owner/user/test/check_user.f90', 'program check_user'//nl// &
            '    implicit none'//nl//'end program check_user'//nl)

        ! A try that was killed.
        call write_text(scratch//'/owner/user/build/fo/pins', 'looked 0'//nl//'broken '//lib_new//nl// &
            'trying '//lib_old//' '//lib_new//nl)
        call write_text(scratch//'/owner/user/fpm.toml', &
            user_manifest('true', lib_new, other_new)//UNEDITED//nl)
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_process_ok(result, 'build after a killed try')
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), manifest, 'old commit is back')

        ! The project's own error is no reason to keep or blame a commit.
        other_old = other_new
        call other_library('3')
        call commit('other', other_new)
        call write_text(scratch//'/owner/user/src/user.f90', 'module user'//nl//'    wrong'//nl// &
            'end module user'//nl)
        call end_pause()
        call fo('user', argv('build'), 'FO_LOCKED=0')
        call assert_true(result%exit_code /= 0, 'own error fails the build')
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), manifest, 'pins stay')
        call assert_true(index(result%stderr, 'breaks the build') == 0, 'no dependency is blamed')
        call write_text(scratch//'/owner/user/src/user.f90', program_text)

        call write_text(scratch//'/away', '[url "file:///nowhere/"]'//nl// &
            'insteadOf = "file://'//scratch//'/owner/"'//nl)
        call end_pause()
        call fo('user', argv('build'), 'FO_LOCKED=0', 'GIT_CONFIG_GLOBAL='//scratch//'/away')
        call assert_process_ok(result, 'build without a network')
        call assert_true(index(result%stderr, 'fo: update') == 0, 'nothing said about the network')
        call assert_equal_string(read_text(scratch//'/owner/user/fpm.toml'), manifest, 'pins stay offline')
        call end_pause()
        call fo('user', argv('test'), 'FO_LOCKED=0')
        call assert_contains(read_text(scratch//'/owner/user/fpm.toml'), other_new, 'fo test raises too')
    end subroutine following

    function user_manifest(setting, lib, other) result(text)
        character(len=*), intent(in) :: setting, lib, other
        character(len=:), allocatable :: text

        text = 'name = "user"'//nl//'[extra.fo]'//nl//'raise-pins = '//setting//nl// &
            '[dependencies]'//nl//pin('lib', lib)//pin('other', other)
    end function user_manifest

    function pin(name, revision) result(line)
        character(len=*), intent(in) :: name, revision
        character(len=:), allocatable :: line

        line = name//' = { git = "file://'//scratch//'/owner/'//name//'", rev = "'//revision//'" }'//nl
    end function pin

    subroutine end_pause()
        !! As if the last look were long ago.
        character(len=:), allocatable :: text

        text = read_text(scratch//'/owner/user/build/fo/pins')
        call write_text(scratch//'/owner/user/build/fo/pins', 'looked 0'//text(index(text, nl):))
    end subroutine end_pause

    subroutine other_library(number)
        character(len=*), intent(in) :: number

        call write_text(scratch//'/owner/other/fpm.toml', 'name = "other"'//nl)
        call write_text(scratch//'/owner/other/src/other.f90', 'module other'//nl// &
            '    implicit none'//nl//'    integer, parameter :: number = '//number//nl// &
            'end module other'//nl)
    end subroutine other_library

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

    subroutine fo(name, arguments, variable, second_variable)
        character(len=*), intent(in) :: name
        type(string_list_t), intent(in) :: arguments
        character(len=*), intent(in), optional :: variable, second_variable
        type(string_list_t) :: environment

        if (present(variable)) environment = argv(variable)
        if (present(second_variable)) environment = argv(variable, second_variable)
        call run_fo(driver, arguments, scratch//'/owner/'//name, scratch//'/cache', result, &
            environment, timeout_ms=60000)
    end subroutine fo

end program test_pins
