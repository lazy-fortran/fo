program test_change_watch_output_ancestor
    !! Creating the parent directories of a relative CMake build root
    !! (FO_CMAKE_BUILD_DIR=build_cmake/<config>) inside a fresh project is
    !! fo's own output, not an input change. Inputs placed beside the build
    !! root inside such a parent still report.
    use fo_change_watch, only: change_watch_t, change_watch_add_root, change_watch_close, &
        change_watch_init, change_watch_poll, change_watch_relevant
    use fo_fs, only: fs_make_dir, fs_remove_tree
    use fo_util, only: make_tmpfile
    implicit none
    character(len=4096) :: root, parent, output, event
    type(change_watch_t) :: watch, portable
    integer :: ierr, kind, i, stage
    logical :: got

    ierr = 0
    kind = 0
    call make_tmpfile('fo-change-output-ancestor', root)
    call fs_make_dir(trim(root))
    parent = trim(root)//'/build_cmake'
    output = trim(parent)//'/ff-Debug'

    ! Portable relevance rule shared by the fallback watcher and fo watch.
    stage = 1
    allocate (portable%roots(1), portable%active(1))
    portable%roots(1) = root
    portable%active(1) = .true.
    portable%n_roots = 1
    portable%excluded_root = output
    if (.not. change_watch_relevant(portable, trim(root))) call fail()
    if (.not. change_watch_relevant(portable, trim(root)//'/input.f90')) call fail()
    if (change_watch_relevant(portable, trim(parent))) call fail()
    if (change_watch_relevant(portable, trim(output))) call fail()
    if (change_watch_relevant(portable, trim(output)//'/CMakeCache.txt')) call fail()
    if (.not. change_watch_relevant(portable, trim(parent)//'/beside.f90')) call fail()
    if (.not. change_watch_relevant(portable, trim(root)//'/build_cmake2')) call fail()

    stage = 2
    call change_watch_init(watch, trim(root), ierr)
    if (ierr /= 0) call fail()
    root = watch%roots(1)
    parent = trim(root)//'/build_cmake'
    output = trim(parent)//'/ff-Debug'
    watch%excluded_root = output
    call change_watch_add_root(watch, trim(root), ierr)
    if (ierr /= 0) call fail()

    ! fo configures CMake into a build root whose parent does not exist yet.
    stage = 3
    call fs_make_dir(trim(parent))
    call fs_make_dir(trim(output))
    call write_file(trim(output)//'/CMakeCache.txt')
    do i = 1, 5
        call change_watch_poll(watch, 100, event, kind, got, ierr)
        if (ierr /= 0 .or. kind /= 0) call fail()
    end do

    ! The parent stays subscribed, so an input beside the build root reports.
    stage = 4
    call write_file(trim(parent)//'/beside.f90')
    call change_watch_poll(watch, 10000, event, kind, got, ierr)
    if (ierr /= 0 .or. kind == 0) call fail()

    stage = 5
    do i = 1, 20
        call change_watch_poll(watch, 50, event, kind, got, ierr)
        if (ierr /= 0) call fail()
        if (kind == 0) exit
    end do
    call write_file(trim(root)//'/input.f90')
    call change_watch_poll(watch, 10000, event, kind, got, ierr)
    if (ierr /= 0 .or. kind == 0) call fail()

    call change_watch_close(watch)
    call fs_remove_tree(trim(root))
    print *, 'change watch: build-root ancestors are output, siblings stay inputs'
contains
    subroutine write_file(path)
        character(len=*), intent(in) :: path
        integer :: unit
        open (newunit=unit, file=path, status='replace', action='write')
        write (unit, '(a)') 'x'
        close (unit)
    end subroutine write_file

    subroutine fail()
        print '(a,i0,a,i0,a,i0)', 'stage ', stage, ' ierr ', ierr, ' kind ', kind
        call fs_remove_tree(trim(root))
        error stop 'change watch output-ancestor contract failed'
    end subroutine fail
end program test_change_watch_output_ancestor
