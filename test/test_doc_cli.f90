program test_doc_cli
    use fo_test_harness, only: string_list_t, process_result_t, list_add
    use fo_test_harness, only: make_scratch, join_path, write_text, read_text, remove_tree
    use fo_test_harness, only: assert_true, assert_equal_string, assert_equal_integer
    use fo_test_harness, only: assert_contains, assert_not_contains, file_exists
    use fo_test_harness, only: finish_assertions
    use fo_test_cli, only: resolve_driver, run_fo
    use fo_fake_tool, only: fake_tool_dispatch, install_fake_tool
    implicit none

    character(len=*), parameter :: LF = new_line('a')
    character(:), allocatable :: driver, scratch, tools, calls, cache, project, ford
    character(:), allocatable :: commit, empty_path
    character(len=4096) :: system_path
    type(process_result_t) :: result

    call fake_tool_dispatch()
    call resolve_driver(driver)
    call make_scratch('fo-doc-cli', scratch)
    call get_environment_variable('PATH', system_path)
    tools = join_path(scratch, 'tools')
    calls = join_path(scratch, 'fdoc-calls')
    cache = join_path(scratch, 'cache')
    call install_fake_tool(join_path(tools, 'fdoc'), &
        'append '//calls//' "$ARGS\n"'//LF// &
        'ifexists build/doc-media/order.txt append '//calls//' "saw-media\n"')

    project = join_path(scratch, 'manifest')
    call write_examples(project)
    call write_text(join_path(project, 'fpm.toml'), &
        'name = "docdemo"'//LF// &
        '[extra.fdoc]'//LF// &
        'project = "Demo" # fdoc reads this table itself'//LF// &
        '[extra.fo.doc]'//LF// &
        'examples = [' //LF// &
        '  "second", # listed order, not name order'//LF// &
        '  "first",'//LF// &
        ']'//LF)
    call write_text(join_path(project, 'build/doc-media/stale.svg'), '<svg/>')
    call doc(project, ['doc'])
    call assert_equal_integer(result%exit_code, 0, 'fo doc succeeds: '//result%stderr)
    call assert_equal_string(read_text(join_path(project, 'build/doc-media/order.txt')), &
        'second'//LF//'first'//LF, 'examples run in listed order inside build/doc-media')
    call assert_true(.not. file_exists(join_path(project, 'build/doc-media/stale.svg')), &
        'build/doc-media starts empty')
    call assert_contains(read_text(calls), 'fpm.toml -o build/doc --config media_dir = "', &
        'fdoc gets the manifest, build/doc and the media directory')
    call assert_contains(read_text(calls), '/build/doc-media"'//LF//'saw-media'//LF, &
        'fdoc runs after the examples wrote their files')
    call assert_equal_string(read_text(join_path(project, 'build/doc-media/first.txt')), &
        'first output'//LF, 'example output lands in <name>.txt')

    call remove_tree(calls)
    call doc(project, [character(len=16) :: 'doc', '--no-examples'])
    call assert_equal_integer(result%exit_code, 0, '--no-examples succeeds')
    call assert_true(.not. file_exists(join_path(project, 'build/doc-media/order.txt')), &
        '--no-examples runs no example')
    call assert_contains(read_text(calls), 'fpm.toml -o build/doc', '--no-examples still runs fdoc')

    ford = join_path(scratch, 'ford')
    call write_examples(ford)
    call write_text(join_path(ford, 'fpm.toml'), 'name = "forddemo"'//LF)
    call write_text(join_path(ford, 'ford.md'), &
        'project: Demo'//LF//'output_dir: ./site'//LF// &
        'fo_doc_examples: first'//LF//'    second'//LF//LF//'Front page.'//LF)
    call remove_tree(calls)
    call doc(ford, ['doc'])
    call assert_equal_integer(result%exit_code, 0, 'ford.md project succeeds: '//result%stderr)
    call assert_equal_string(read_text(join_path(ford, 'build/doc-media/order.txt')), &
        'first'//LF//'second'//LF, 'fo_doc_examples run in listed order')
    call assert_contains(read_text(calls), 'ford.md --config media_dir', &
        'fdoc gets ford.md and keeps its output_dir')
    call assert_not_contains(read_text(calls), ' -o ', 'a set output_dir is not overridden')

    call write_text(join_path(project, 'fpm.toml'), &
        'name = "docdemo"'//LF//'[extra.fdoc]'//LF//'[extra.fo.doc]'//LF// &
        'examples = ["first", "missing", "second"]'//LF)
    call remove_tree(calls)
    call doc(project, ['doc'])
    call assert_true(result%exit_code /= 0, 'a failing example fails fo doc')
    call assert_equal_string(read_text(join_path(project, 'build/doc-media/order.txt')), &
        'first'//LF, 'examples after the failure do not run')
    call assert_true(.not. file_exists(calls), 'fdoc does not run after a failed example')

    call install_fake_tool(join_path(tools, 'fdoc'), 'exit 3')
    call doc(project, [character(len=16) :: 'doc', '--no-examples'])
    call assert_true(result%exit_code /= 0, 'a failing fdoc fails fo doc')

    call doc(project, [character(len=16) :: 'doc', '--help'])
    commit = pinned_commit(result%stdout)
    call assert_equal_integer(len(commit), 40, 'help names the pinned fdoc commit')
    empty_path = join_path(scratch, 'empty-path')
    call write_text(join_path(empty_path, '.keep'), '')
    call install_fake_tool(join_path(cache, 'tools/fdoc/'//commit//'/bin/fdoc'), &
        'append '//calls//' "cached $ARGS\n"')
    call remove_tree(calls)
    call doc(project, [character(len=16) :: 'doc', '--no-examples'], empty_path)
    call assert_equal_integer(result%exit_code, 0, 'cached fdoc succeeds: '//result%stderr)
    call assert_contains(read_text(calls), 'cached fpm.toml', &
        'without fdoc on PATH the cached pinned build runs')

    call remove_tree(scratch)
    call finish_assertions()
    write (*, '(a)') 'doc-cli: tables, example order, failures and fdoc resolution pass'

contains

    subroutine doc(cwd, words, path)
        character(len=*), intent(in) :: cwd, words(:)
        character(len=*), intent(in), optional :: path
        type(string_list_t) :: arguments, environment
        integer :: i

        do i = 1, size(words)
            call list_add(arguments, trim(words(i)))
        end do
        if (present(path)) then
            call list_add(environment, 'PATH='//path)
        else
            call list_add(environment, 'PATH='//tools//':'//trim(system_path))
        end if
        call run_fo(driver, arguments, cwd, cache, result, environment)
    end subroutine doc

    subroutine write_examples(root)
        character(len=*), intent(in) :: root

        call write_example(root, 'first')
        call write_example(root, 'second')
    end subroutine write_examples

    subroutine write_example(root, name)
        !! Appends its name to order.txt in its working directory.
        character(len=*), intent(in) :: root, name

        call write_text(join_path(root, 'example/'//name//'.f90'), &
            'program '//name//LF// &
            '    integer :: u'//LF// &
            "    open (newunit=u, file='order.txt', position='append', action='write')"//LF// &
            "    write (u, '(a)') '"//name//"'"//LF// &
            '    close (u)'//LF// &
            "    print '(a)', '"//name//" output'"//LF// &
            'end program '//name//LF)
    end subroutine write_example

    function pinned_commit(help) result(commit)
        character(len=*), intent(in) :: help
        character(:), allocatable :: commit
        integer :: at

        commit = ''
        at = index(help, ' at ', back=.true.)
        if (at == 0) return
        commit = trim(adjustl(help(at + 4:)))
        if (len(commit) > 40) commit = commit(:40)
    end function pinned_commit

end program test_doc_cli
