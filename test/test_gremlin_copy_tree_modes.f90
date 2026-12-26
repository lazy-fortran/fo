module fo_sync_count
    !! Counts fsync in this test program in place of the C library.
    use, intrinsic :: iso_c_binding, only: c_int
    implicit none
    integer :: syncs = 0
contains
    integer(c_int) function counted_fsync(file) bind(C, name='fsync')
        integer(c_int), value :: file
        if (file >= 0) syncs = syncs + 1
        counted_fsync = 0
    end function counted_fsync
end module fo_sync_count

program test_gremlin_copy_tree_modes
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use fortstd_status, only: status_t
    use fortstd_system, only: file_write_all
    use fo_input_tree, only: tree_copy
    use fo_sync_count, only: syncs
    use fo_fs, only: fs_make_dir, fs_remove_tree, fs_write_text
    use fo_process, only: process_getpid
    use fo_util, only: read_text_file, temporary_root
    implicit none

    interface
        integer(c_int) function c_chmod(path, mode) bind(C, name='chmod')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
        end function c_chmod
        integer(c_int) function c_symlink(target, path) bind(C, name='symlink')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: target(*), path(*)
        end function c_symlink
        integer(c_int) function c_access(path, mode) bind(C, name='access')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
        end function c_access
    end interface

    character(len=512) :: root, ephemeral, text, pid_text
    integer(c_int) :: rc
    integer :: pid, code
    type(status_t) :: status

    pid = process_getpid()
    write(pid_text, '(i0)') pid
    root = temporary_root()//'/fo-copy-modes-'//trim(pid_text)
    call fs_remove_tree(trim(root))
    call fs_make_dir(trim(root))
    call fs_make_dir(trim(root)//'/source')
    call fs_make_dir(trim(root)//'/source/nested')
    call fs_write_text(trim(root)//'/source/executable', 'payload')
    call fs_write_text(trim(root)//'/source/nested/data', 'nested bytes')
    rc = c_chmod(trim(root)//'/source/executable'//c_null_char, 493_c_int)
    call check(rc == 0, 'prepare executable source mode')
    rc = c_symlink('executable'//c_null_char, &
        (trim(root)//'/source/allowed-link')//c_null_char)
    call check(rc == 0, 'prepare allowed relative symlink')

    syncs = 0
    ephemeral = trim(root)//'/ephemeral'
    call tree_copy(trim(root)//'/source', trim(ephemeral), code)
    call check(code == 0, 'ephemeral tree copy succeeds')
    call check(syncs == 0, 'ephemeral tree copy performs zero per-file syncs')
    call file_write_all(trim(root)//'/kept', 'x', status, permanent=.true.)
    call check(syncs > 0, 'the count sees the syncs of a permanent file')
    call read_text_file(trim(ephemeral)//'/nested/data', text)
    call check(index(text, 'nested bytes') > 0, 'ephemeral copy preserves nested bytes')
    call check(c_access((trim(ephemeral)//'/executable')//c_null_char, 1_c_int) == 0, &
        'ephemeral copy preserves executable mode')
    call read_text_file(trim(ephemeral)//'/allowed-link', text)
    call check(index(text, 'payload') > 0, 'ephemeral copy preserves allowed symlink')
    call fs_remove_tree(trim(root))

contains

    subroutine check(condition, description)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: description
        if (.not. condition) then
            write(*, '(a)') 'FAIL: '//description
            error stop 1
        end if
    end subroutine check

end program test_gremlin_copy_tree_modes
