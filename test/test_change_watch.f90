program test_change_watch
    !! New folders, lost changes, retired and closed roots.
    use, intrinsic :: iso_c_binding, only: c_int
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_system, only: time_steady
    use fo_change_watch, only: change_watch_t, change_watch_add_context, change_watch_add_root, &
        change_watch_close, change_watch_init, change_watch_poll, CHANGE_DELETE, CHANGE_MODIFY, &
        CHANGE_RECONCILE
    use fo_fs, only: fs_make_dir, fs_remove_file, fs_remove_tree
    use fo_gremlin_generation, only: generation_context_t
    use fo_util, only: make_tmpfile
    implicit none
    interface
        integer(c_int) function close_fd(fd) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: fd
        end function close_fd
    end interface
    integer(int64), parameter :: SECOND = 1000000000_int64
    type(change_watch_t) :: watch
    type(generation_context_t) :: context
    character(len=4096) :: root, other, directory, file, event
    integer :: ierr, kind, i, stage
    logical :: got, quiet

    call make_tmpfile('fo-change', root)
    call fs_make_dir(trim(root)//'/project')
    call fs_make_dir(trim(root)//'/other')

    stage = 1
    call change_watch_init(watch, trim(root)//'/project', ierr)
    if (ierr /= 0) call fail()
    root = watch%roots(1)(:len_trim(watch%roots(1)) - len('/project'))
    other = trim(root)//'/other'
    directory = trim(root)//'/project/nested'
    file = trim(directory)//'/input'
    call settle()

    ! A new folder with contents is one reconciliation, and later changes in it
    ! are seen.
    stage = 2
    call fs_make_dir(trim(directory))
    call write_file(trim(file))
    call expect(CHANGE_RECONCILE, '')
    call settle()
    call write_file(trim(file))
    call expect(CHANGE_MODIFY, trim(file))
    call settle()

    ! More changes than the system remembers. No folder is involved, so a
    ! reconciliation can only mean that some were lost. macOS may keep all.
    stage = 3
    do i = 1, 20000
        call write_file(trim(file))
        call fs_remove_file(trim(file))
    end do
    kind = 0
    do i = 1, 100000
        call change_watch_poll(watch, 200, event, kind, got, ierr)
        if (ierr /= 0) call fail()
        if (.not. got .or. kind == CHANGE_RECONCILE) exit
    end do
    if (kind /= CHANGE_RECONCILE .and. is_linux()) call fail()
    call settle()
    call write_file(trim(file))
    call expect(CHANGE_MODIFY, trim(file))
    call fs_remove_file(trim(file))
    call expect(CHANGE_DELETE, trim(file))

    ! A root that no context declares any more is silent.
    stage = 4
    call change_watch_add_root(watch, trim(other), ierr)
    if (ierr /= 0) call fail()
    call write_file(trim(other)//'/first')
    call expect(CHANGE_MODIFY, trim(other)//'/first')
    call change_watch_add_context(watch, context, ierr)
    if (ierr /= 0) call fail()
    call write_file(trim(other)//'/second')
    call settle(silent=trim(other))

    ! A single file as root, not its neighbour.
    stage = 5
    call change_watch_add_root(watch, trim(other)//'/first', ierr)
    if (ierr /= 0) call fail()
    call write_file(trim(other)//'/second')
    call write_file(trim(other)//'/first')
    call expect(CHANGE_MODIFY, trim(other)//'/first', not_this=trim(other)//'/second')
    call settle()

    ! A root whose parents are missing too.
    stage = 6
    call change_watch_add_root(watch, trim(other)//'/x/y', ierr)
    if (ierr /= 0) call fail()
    call fs_make_dir(trim(other)//'/x')
    call expect(CHANGE_RECONCILE, '')
    call fs_make_dir(trim(other)//'/x/y')
    call expect(CHANGE_RECONCILE, '')
    call write_file(trim(other)//'/x/y/z')
    call expect(CHANGE_MODIFY, trim(other)//'/x/y/z')

    ! A failure of the system does not look like silence.
    stage = 7
    if (is_linux()) then
        ierr = close_fd(int(watch%queue%watcher, c_int))
        call change_watch_poll(watch, 0, event, kind, got, ierr)
        if (ierr /= 9) call fail()
    end if
    call change_watch_close(watch)
    call fs_remove_tree(trim(root))
    print '(a)', 'change watch: folders, lost changes, roots and errors passed'

contains

    logical function is_linux()
        inquire (file='/proc/sys/fs/inotify/max_queued_events', exist=is_linux)
    end function is_linux

    subroutine expect(wanted, path, not_this)
        integer, intent(in) :: wanted
        character(len=*), intent(in) :: path
        character(len=*), intent(in), optional :: not_this
        integer(int64) :: start

        start = time_steady()
        do while (time_steady() - start < 10*SECOND)
            call change_watch_poll(watch, 200, event, kind, got, ierr)
            if (ierr /= 0) call fail()
            if (got .and. kind == wanted .and. event == path) return
            if (present(not_this) .and. got) then
                if (event == not_this) call fail()
            end if
        end do
        call fail()
    end subroutine expect

    subroutine settle(silent)
        !! macOS tells many changes in batches with pauses, and some twice.
        character(len=*), intent(in), optional :: silent
        integer(int64) :: start

        start = time_steady()
        do while (time_steady() - start < 30*SECOND)
            call change_watch_poll(watch, 200, event, kind, got, ierr, quiet)
            if (ierr /= 0) call fail()
            if (present(silent) .and. got) then
                if (index(event, silent) == 1) call fail()
            end if
            if (quiet) return
        end do
        call fail()
    end subroutine settle

    subroutine write_file(path)
        character(len=*), intent(in) :: path
        integer :: unit, status

        open (newunit=unit, file=path, status='replace', iostat=status)
        if (status /= 0) call fail()
        write (unit, '(a)') 'input'
        close (unit)
    end subroutine write_file

    subroutine fail()
        print '(a,i0,a,i0,a,i0,3a,l1)', 'stage ', stage, ' error ', ierr, ' kind ', kind, &
            ' path "', trim(event), '" got ', got
        call change_watch_close(watch)
        call fs_remove_tree(trim(root))
        error stop 1
    end subroutine fail
end program test_change_watch
