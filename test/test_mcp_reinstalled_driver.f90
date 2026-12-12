program test_mcp_reinstalled_driver
    !! A running `fo mcp-server` whose executable is reinstalled (a new file
    !! renamed over its path) replaces itself by the new image while idle and
    !! keeps serving the same session, so no request is answered by a stale
    !! binary. On Linux /proc/<pid>/exe shows which image runs; elsewhere the
    !! test checks only that the session survives.
    use fo_fs, only: fs_copy_exec, fs_rename, fs_realpath, fs_sleep_ms
    use fo_test_cli, only: resolve_driver
    use fo_test_harness, only: make_scratch, make_directory, write_text, remove_tree, &
        assert_true, finish_assertions
    use fo_test_json, only: json_value_t, json_member, json_size, json_string_value
    use fo_test_mcp_session, only: mcp_session_t, mcp_session_start, &
        mcp_session_request, mcp_session_notify, mcp_session_shutdown
    implicit none

    character(:), allocatable :: driver, scratch, installed, staged, project
    character(len=4096) :: resolved
    character(len=32) :: pid_text
    type(mcp_session_t) :: server
    type(json_value_t) :: response
    integer :: attempt, exit_code
    logical :: proc_available, current

    call resolve_driver(driver)
    call make_scratch('fo-mcp-reinstall', scratch)
    project = scratch//'/project'
    call make_directory(project)
    call make_directory(scratch//'/bin')
    call write_text(project//'/fpm.toml', 'name = "reinstall_probe"'//new_line('a'))
    installed = scratch//'/bin/fo'
    staged = scratch//'/bin/fo.new'
    call assert_true(fs_copy_exec(driver, installed) == 0, 'installs a private fo copy')

    call mcp_session_start(server, installed, project, scratch//'/cache', &
        scratch//'/state', scratch//'/mcp.stderr')
    call mcp_session_request(server, 'initialize', &
        '{"protocolVersion":"2025-11-25","capabilities":{},'// &
        '"clientInfo":{"name":"fo-reinstall-test","version":"1"}}', response)
    call mcp_session_notify(server, 'notifications/initialized')
    call mcp_session_request(server, 'tools/list', '', response)
    call assert_true(json_size(json_member(json_member(response, 'result'), 'tools')) > 0, &
        'the original image serves tools/list')

    ! Reinstall as an installer does: a new file renamed over the path.
    call assert_true(fs_copy_exec(driver, staged) == 0, 'stages a new fo')
    call assert_true(fs_rename(staged, installed) == 0, 'replaces the installed fo')

    write (pid_text, '(i0)') server%pid
    call fs_realpath('/proc/self/exe', resolved, proc_available)
    if (proc_available) then
        ! While the old image runs, its /proc link names a deleted file.
        current = .false.
        do attempt = 1, 100
            call fs_realpath('/proc/'//trim(pid_text)//'/exe', resolved, current)
            if (current) exit
            call fs_sleep_ms(100)
        end do
        call assert_true(current, 'the idle server runs the reinstalled image')
    end if

    call mcp_session_request(server, 'tools/list', '', response)
    call assert_true(json_size(json_member(json_member(response, 'result'), 'tools')) > 0, &
        'the same session is served after the reinstall')
    call mcp_session_shutdown(server, exit_code)
    call assert_true(exit_code == 0, 'the server shuts down cleanly')

    call remove_tree(scratch)
    call finish_assertions()
    write (*, '(a)') 'mcp reinstalled driver: passed'
end program test_mcp_reinstalled_driver
