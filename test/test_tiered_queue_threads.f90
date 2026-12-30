program test_tiered_queue_threads
    !! fo's compile workers restore cached results from many OpenMP threads
    !! at once, and each restore queues the result for the disk. The first
    !! restores race to name the process's queue and all of them append to
    !! it: every queued result must survive and reach the disk at the flush.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use fortsched_immutable_store, only: immutable_tree_entry_t
    use fortsched_action_result_store, only: action_result_store_t, &
        action_result_store_init, action_result_publish_files, &
        action_result_lookup, action_result_store_policy, ACTION_RESULT_OK
    use fortsched_tiered_store, only: tiered_read_store, tiered_write_store, tiered_key, &
        tiered_flush
    use fo_test_harness, only: make_scratch, make_directory, write_text, remove_tree, &
        assert_true, finish_assertions
    implicit none

    interface
        integer(c_int) function setenv(name, value, overwrite) bind(C, name='setenv')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: overwrite
        end function setenv
    end interface

    integer, parameter :: n = 256
    character(:), allocatable :: scratch, disk_root
    character(len=512) :: source(1)
    character(len=32) :: key
    character(len=64) :: result_id
    type(immutable_tree_entry_t) :: entry(1)
    type(immutable_tree_entry_t), allocatable :: hits(:)
    type(action_result_store_t) :: store, disk
    integer :: k, status, published, persisted

    call make_scratch('fo-tiered-threads', scratch)
    disk_root = scratch//'/disk/store'
    call make_directory(scratch//'/ram')
    status = setenv('FX_CACHE_RAM_DIR'//c_null_char, scratch//'/ram'//c_null_char, 1_c_int)
    ! The scratch is no tmpfs, whose free space would otherwise bound the tier.
    status = setenv('FX_CACHE_RAM_MAX_SIZE'//c_null_char, '64M'//c_null_char, 1_c_int)
    ! As fo runs its cache: recomputable entries, no fsync.
    call action_result_store_policy(durable=.false.)
    entry(1)%path = 'object.o'
    entry(1)%role = 'object'
    entry(1)%mode = 420
    call tiered_write_store(disk_root, store, status)
    published = 0
    do k = 1, n
        write (key, '(a,i0)') 'result-', k
        write (source(1), '(a,i0,a)') scratch//'/object-', k, '.o'
        call write_text(trim(source(1)), 'object '//trim(key)//new_line('a'))
        call action_result_publish_files(store, tiered_key(disk_root, store, trim(key)), &
            source, entry, result_id, status)
        if (status == ACTION_RESULT_OK) published = published + 1
    end do
    call assert_true(published == n, 'publishes every result to the RAM tier')

    !$omp parallel do schedule(dynamic, 1)
    do k = 1, n
        call restore(k)
    end do
    !$omp end parallel do
    call tiered_flush()

    call action_result_store_init(disk, disk_root, status)
    persisted = 0
    do k = 1, n
        write (key, '(a,i0)') 'result-', k
        call action_result_lookup(disk, trim(key), hits, result_id, status)
        if (status == ACTION_RESULT_OK) persisted = persisted + 1
    end do
    call assert_true(persisted == n, 'every result restored by concurrent threads is persisted')
    call remove_tree(scratch)
    call finish_assertions()
    write (*, '(a)') 'tiered queue threads: passed'

contains

    subroutine restore(k)
        integer, intent(in) :: k
        type(action_result_store_t) :: reader
        character(len=32) :: reader_key
        integer :: reader_status, reader_tier

        write (reader_key, '(a,i0)') 'result-', k
        call tiered_read_store(disk_root, trim(reader_key), .true., reader, reader_tier, &
            reader_status)
    end subroutine restore
end program test_tiered_queue_threads
