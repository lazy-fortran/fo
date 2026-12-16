module fo_stat_memo
    !! File hashes reused within a process under a complete change fingerprint.
    !! Persisted observations carry the complete fingerprint (times, size,
    !! device, inode), so another process reuses them without rehashing.
    !!
    !! The memo lives under the shared cache root so it survives a project-scoped
    !! `fo clean` and is reused across builds. Access is guarded by a named
    !! critical so the parallel link loop can hash program objects safely.
    use fortstd_hash, only: sha256_file, fnv1a_string
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, c_null_char, &
        c_size_t, c_intptr_t
    implicit none
    private
    public :: memo_hash_file, memo_save, memo_reset
    public :: memo_hash_file_for_test

    integer, parameter :: CAP = 131072 ! bounded metadata, including captured SDK headers
    integer, parameter :: PATH_LEN = 512
    integer, parameter :: HASH_LEN = 64
    integer, parameter :: HASH_ATTEMPTS = 3

    abstract interface
        subroutine sha256_provider(path, hash, ierr)
            character(len=*), intent(in) :: path
            character(len=64), intent(out) :: hash
            integer, intent(out) :: ierr
        end subroutine sha256_provider
    end interface

    interface
        integer(c_int) function fo_c_mkstemp(path) bind(C, name='mkstemp')
            import :: c_char, c_int
            character(kind=c_char), intent(inout) :: path(*)
        end function fo_c_mkstemp

        integer(c_int) function fo_c_close(fd) bind(C, name='close')
            import :: c_int
            integer(c_int), value :: fd
        end function fo_c_close

        integer(c_intptr_t) function fo_c_write(fd, bytes, count) &
                bind(C, name='write')
            import :: c_int, c_char, c_size_t, c_intptr_t
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: bytes(*)
            integer(c_size_t), value :: count
        end function fo_c_write
    end interface

    interface
        integer(c_int) function fo_c_stat_change_fingerprint( &
                path, mtime_ns, ctime_ns, size, device, inode) &
                bind(C, name='fo_c_stat_change_fingerprint')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: path(*)
            integer(c_long_long), intent(out) :: mtime_ns, ctime_ns, size, device, inode
        end function fo_c_stat_change_fingerprint
    end interface

    type :: memo_entry_t
        character(len=:), allocatable :: path
        character(len=HASH_LEN) :: hash = ''
        integer(c_long_long) :: mtime = 0, ctime = 0, size = 0
        integer(c_long_long) :: device = -1, inode = -1
    end type memo_entry_t

    !! Open-addressed table, a power of two in size and at most half full,
    !! grown on demand up to CAP entries. An entry without a path is free.
    type(memo_entry_t), allocatable, save :: table(:)
    integer, save :: n_used = 0
    logical, save :: loaded = .false.
    logical, save :: dirty = .false.

contains

    subroutine memo_hash_file(path, hash, ierr)
        character(len=*), intent(in) :: path
        character(len=HASH_LEN), intent(out) :: hash
        integer, intent(out) :: ierr

        call memo_hash_file_impl(path, hash, ierr)
    end subroutine memo_hash_file

    subroutine memo_hash_file_for_test(path, hash, ierr, provider)
        !! Test seam at the fx boundary: the provider must compute a real SHA256.
        !! Ordinary callers cannot override memo_hash_file's fx provider.
        character(len=*), intent(in) :: path
        character(len=HASH_LEN), intent(out) :: hash
        integer, intent(out) :: ierr
        procedure(sha256_provider) :: provider

        call memo_hash_file_impl(path, hash, ierr, provider)
    end subroutine memo_hash_file_for_test

    subroutine memo_hash_file_impl(path, hash, ierr, provider)
        !! Reuse only a digest observed under the same complete stat key.
        !! ierr is nonzero when hashing fails or a stable snapshot cannot be
        !! established within the bounded retry count.
        character(len=*), intent(in) :: path
        character(len=HASH_LEN), intent(out) :: hash
        integer, intent(out) :: ierr
        procedure(sha256_provider), optional :: provider

        integer(c_long_long) :: mt, ct, sz, stable_mt, stable_ct, stable_size
        integer(c_long_long) :: dev, ino, stable_dev, stable_ino
        integer :: slot
        integer(c_int) :: stat_rc
        logical :: stable, hit

        hash = ''
        ierr = 0
        hit = .false.

        !$omp critical (fo_stat_memo)
        if (.not. loaded) call load_impl()
        stat_rc = fo_c_stat_change_fingerprint( &
            trim(path)//c_null_char, mt, ct, sz, dev, ino)
        if (stat_rc /= 0) then
            ierr = 1
            hash = ''
        else
            slot = find_slot(path)
            if (slot > 0) then
                if (allocated(table(slot)%path)) then
                    associate (e => table(slot))
                        hit = e%path == trim(path) .and. &
                            e%mtime == mt .and. e%ctime == ct .and. &
                            e%size == sz .and. e%device == dev .and. &
                            e%inode == ino
                        if (hit) hash = e%hash
                    end associate
                end if
            end if
        end if
        !$omp end critical (fo_stat_memo)

        if (ierr /= 0 .or. hit) return

        ! Hashing can read a large object file. Keep it outside the table lock
        ! so independent cold misses can make progress concurrently.
        call hash_with_stable_stat(path, mt, ct, sz, dev, ino, &
            hash, ierr, stable, provider)
        if (ierr /= 0 .or. .not. stable) return
        stable_mt = mt
        stable_ct = ct
        stable_size = sz
        stable_dev = dev
        stable_ino = ino

        ! Another thread may have populated or displaced this slot while the
        ! digest was computed. Publish only if the path still has this exact
        ! stable fingerprint, using a freshly located slot.
        !$omp critical (fo_stat_memo)
        stat_rc = fo_c_stat_change_fingerprint( &
            trim(path)//c_null_char, mt, ct, sz, dev, ino)
        if (stat_rc == 0 .and. mt == stable_mt .and. ct == stable_ct .and. &
            sz == stable_size .and. dev == stable_dev .and. ino == stable_ino) then
            call put_entry(path, mt, ct, sz, dev, ino, hash)
            dirty = .true.
        end if
        !$omp end critical (fo_stat_memo)
    end subroutine memo_hash_file_impl

    subroutine hash_with_stable_stat(path, mtime_ns, ctime_ns, size, device, inode, hash, &
            ierr, stable, provider)
        !! Cache only a digest bracketed by matching pre/post stat snapshots.
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(inout) :: mtime_ns, ctime_ns, size, device, inode
        character(len=HASH_LEN), intent(out) :: hash
        integer, intent(out) :: ierr
        logical, intent(out) :: stable
        procedure(sha256_provider), optional :: provider

        integer(c_long_long) :: after_mtime, after_ctime, after_size
        integer(c_long_long) :: after_device, after_inode
        integer(c_int) :: stat_rc
        integer :: attempt

        stable = .false.
        ierr = 0
        hash = ''
        do attempt = 1, HASH_ATTEMPTS
            if (present(provider)) then
                call provider(path, hash, ierr)
            else
                call sha256_file(path, hash, ierr)
            end if
            if (ierr /= 0) then
                hash = ''
                return
            end if

            stat_rc = fo_c_stat_change_fingerprint( &
                trim(path)//c_null_char, after_mtime, after_ctime, after_size, &
                after_device, after_inode)
            if (stat_rc /= 0) then
                ierr = 1
                hash = ''
                return
            end if
            if (mtime_ns == after_mtime .and. ctime_ns == after_ctime .and. &
                size == after_size .and. device == after_device .and. &
                inode == after_inode) then
                stable = .true.
                return
            end if

            mtime_ns = after_mtime
            ctime_ns = after_ctime
            size = after_size
            device = after_device
            inode = after_inode
        end do
        ierr = 1
        hash = ''
    end subroutine hash_with_stable_stat

    integer function find_slot(path) result(slot)
        !! The slot holding path, or the free slot where it belongs; 0 when the
        !! table is empty. A table at CAP may return an occupied victim.
        character(len=*), intent(in) :: path
        integer(8) :: h
        integer :: mask, i, idx

        slot = 0
        if (.not. allocated(table)) return
        mask = size(table) - 1
        h = fnv1a_string(trim(path))
        idx = int(iand(h, int(mask, 8)))
        do i = 0, min(mask, 63)
            slot = idx + 1
            if (.not. allocated(table(slot)%path)) return
            if (table(slot)%path == trim(path)) return
            idx = iand(idx + 1, mask)
        end do
        ! Only a table at CAP fills a probe chain: replace its first entry.
        slot = int(iand(h, int(mask, 8))) + 1
    end function find_slot

    subroutine put_entry(path, mt, ct, sz, dev, ino, hash)
        character(len=*), intent(in) :: path, hash
        integer(c_long_long), intent(in) :: mt, ct, sz, dev, ino
        integer :: slot

        if (.not. allocated(table)) then
            allocate (table(1024))
        else if (2*(n_used + 1) > size(table) .and. size(table) < CAP) then
            call grow_table()
        end if
        slot = find_slot(path)
        if (.not. allocated(table(slot)%path)) n_used = n_used + 1
        table(slot)%path = trim(path)
        table(slot)%hash = hash
        table(slot)%mtime = mt
        table(slot)%ctime = ct
        table(slot)%size = sz
        table(slot)%device = dev
        table(slot)%inode = ino
    end subroutine put_entry

    subroutine grow_table()
        type(memo_entry_t), allocatable :: old(:)
        integer :: i, slot

        call move_alloc(table, old)
        allocate (table(2*size(old)))
        do i = 1, size(old)
            if (.not. allocated(old(i)%path)) cycle
            slot = find_slot(old(i)%path)
            call move_alloc(old(i)%path, table(slot)%path)
            table(slot)%hash = old(i)%hash
            table(slot)%mtime = old(i)%mtime
            table(slot)%ctime = old(i)%ctime
            table(slot)%size = old(i)%size
            table(slot)%device = old(i)%device
            table(slot)%inode = old(i)%inode
        end do
    end subroutine grow_table

    subroutine memo_save()
        !! Persist through a unique, exclusively-created sibling and publish it
        !! only after every write and close succeeded. Concurrent processes may
        !! replace one another's snapshots, but readers always see a whole file.
        character(len=PATH_LEN) :: file
        character(len=PATH_LEN + 32) :: tmp
        character(len=PATH_LEN * 2 + 2) :: quoted_path
        character(len=PATH_LEN * 2 + 256) :: line
        character(kind=c_char) :: ctmp(PATH_LEN + 32)
        character(len=:), allocatable :: block
        integer :: ios, i
        integer(c_int) :: fd, close_rc, stat_rc
        integer(c_long_long) :: mt, ct, sz, dev, ino
        logical :: ok

        !$omp critical (fo_stat_memo)
        if (dirty) then
            call memo_file(file)
            if (len_trim(file) > 0) then
                call ensure_parent(file)
                call make_temp_template(file, tmp, ctmp, ok)
                if (ok) then
                    fd = fo_c_mkstemp(ctmp)
                else
                    fd = -1_c_int
                end if
                if (fd >= 0_c_int) then
                    call temp_path_string(ctmp, tmp)
                    ios = 0
                    block = ''
                    do i = 1, merge(size(table), 0, allocated(table))
                        if (.not. allocated(table(i)%path)) cycle
                        ! An entry whose file is gone or changed can never hit
                        ! again; dropping it keeps the memo from growing.
                        stat_rc = fo_c_stat_change_fingerprint( &
                            table(i)%path//c_null_char, mt, ct, sz, dev, ino)
                        if (stat_rc /= 0) cycle
                        if (mt /= table(i)%mtime .or. ct /= table(i)%ctime .or. &
                            sz /= table(i)%size .or. dev /= table(i)%device .or. &
                            ino /= table(i)%inode) cycle
                        quoted_path = quote_path(table(i)%path)
                        write (line, '(i0,1x,i0,1x,i0,1x,i0,1x,i0,1x,a,1x,a)', &
                            iostat=ios) table(i)%mtime, table(i)%ctime, &
                            table(i)%size, table(i)%device, table(i)%inode, &
                            trim(table(i)%hash), trim(quoted_path)
                        if (ios /= 0) exit
                        block = block//trim(line)//achar(10)
                        if (len(block) >= 65536) then
                            call write_record(fd, block, ios)
                            if (ios /= 0) exit
                            block = ''
                        end if
                    end do
                    if (ios == 0 .and. len(block) > 0) call write_record(fd, block, ios)
                    close_rc = fo_c_close(fd)
                    if (ios == 0 .and. close_rc == 0_c_int) then
                        if (rename_file(tmp, file)) then
                            dirty = .false.
                            call sweep_dead_temps(file)
                        else
                            call remove_temp(tmp)
                        end if
                    else
                        call remove_temp(tmp)
                    end if
                end if
            end if
        end if
        !$omp end critical (fo_stat_memo)
    end subroutine memo_save

    subroutine write_record(fd, line, ios)
        !! Keep the exclusively created descriptor open through all writes;
        !! short writes resume at the first unwritten byte.
        integer(c_int), intent(in) :: fd
        character(len=*), intent(in) :: line
        integer, intent(out) :: ios
        integer :: offset
        integer(c_intptr_t) :: written

        ios = 0
        offset = 1
        do while (offset <= len(line))
            written = fo_c_write(fd, line(offset:), &
                int(len(line) - offset + 1, c_size_t))
            if (written <= 0_c_intptr_t) then
                ios = 1
                return
            end if
            offset = offset + int(written)
        end do
    end subroutine write_record

    subroutine memo_reset()
        !! Drop in-memory state (tests use this to force a reload).
        !$omp critical (fo_stat_memo)
        if (allocated(table)) deallocate (table)
        n_used = 0
        loaded = .false.
        dirty = .false.
        !$omp end critical (fo_stat_memo)
    end subroutine memo_reset

    subroutine load_impl()
        !! Load persisted entries into the table. Caller holds the critical.
        character(len=PATH_LEN) :: file, path
        character(len=HASH_LEN) :: h
        character(len=PATH_LEN * 2 + 256) :: line
        integer(c_long_long) :: mt, ct, sz, dev, ino
        integer :: u, ios, line_ios

        loaded = .true.
        call memo_file(file)
        if (len_trim(file) == 0) return
        open (newunit=u, file=trim(file), status='old', iostat=ios)
        if (ios /= 0) return
        do
            line = ''
            read (u, '(a)', iostat=ios) line
            if (ios < 0) exit
            if (ios /= 0) exit
            h = ''
            path = ''
            read (line, *, iostat=line_ios) mt, ct, sz, dev, ino, h, path
            if (line_ios /= 0) cycle
            if (len_trim(h) /= HASH_LEN) cycle
            if (verify(trim(h), '0123456789abcdefABCDEF') /= 0) cycle
            if (len_trim(path) == 0) cycle
            call put_entry(path, mt, ct, sz, dev, ino, h)
        end do
        close (u)
    end subroutine load_impl

    subroutine memo_file(path)
        !! <cache_root>/stat/v3/memo, honoring FO_CACHE_DIR like fo_cache does.
        !! Resolved here (not via fo_cache) to keep this module dependency-free.
        character(len=*), intent(out) :: path
        character(len=PATH_LEN) :: root

        call get_environment_variable('FO_CACHE_DIR', root)
        if (len_trim(root) == 0) then
            call get_environment_variable('HOME', root)
            if (len_trim(root) == 0) then
                path = ''
                return
            end if
            root = trim(root)//'/.cache/fo'
        end if
        path = trim(root)//'/stat/v3/memo'
    end subroutine memo_file

    subroutine sweep_dead_temps(file)
        !! A writer killed before its rename leaves a full-size memo.tmp.*;
        !! drop those older than an hour. The cap only bounds the directory
        !! far above the largest memo, so the live memo is never trimmed.
        use fo_fs, only: fs_dir_trim_lru
        character(len=*), intent(in) :: file
        integer(c_long_long), parameter :: STAT_DIR_CAP = 1024_c_long_long**3
        integer :: s, removed

        s = index(file, '/', back=.true.)
        if (s > 1) removed = fs_dir_trim_lru(file(1:s - 1), STAT_DIR_CAP, 3600)
    end subroutine sweep_dead_temps

    subroutine ensure_parent(file)
        !! mkdir -p of the memo's parent dir via shell-free C primitive.
        use fo_fs, only: fs_make_dir
        character(len=*), intent(in) :: file
        integer :: s

        s = index(file, '/', back=.true.)
        if (s > 1) call fs_make_dir(file(1:s - 1))
    end subroutine ensure_parent

    subroutine make_temp_template(file, tmp, ctmp, ok)
        character(len=*), intent(in) :: file
        character(len=*), intent(out) :: tmp
        character(kind=c_char), intent(out) :: ctmp(:)
        logical, intent(out) :: ok
        integer :: i, n

        tmp = trim(file)//'.tmp.XXXXXX'
        n = len_trim(tmp)
        ok = n < size(ctmp)
        ctmp = c_null_char
        if (.not. ok) return
        do i = 1, n
            ctmp(i) = tmp(i:i)
        end do
    end subroutine make_temp_template

    function quote_path(path) result(quoted)
        character(len=*), intent(in) :: path
        character(len=PATH_LEN * 2 + 2) :: quoted
        character(len=1), parameter :: quote = achar(39)
        integer :: i, j

        quoted = ''
        j = 1
        quoted(j:j) = quote
        j = j + 1
        do i = 1, len_trim(path)
            quoted(j:j) = path(i:i)
            j = j + 1
            if (path(i:i) == quote) then
                quoted(j:j) = quote
                j = j + 1
            end if
        end do
        quoted(j:j) = quote
    end function quote_path

    subroutine temp_path_string(ctmp, tmp)
        character(kind=c_char), intent(in) :: ctmp(:)
        character(len=*), intent(out) :: tmp
        integer :: i

        tmp = ''
        do i = 1, min(size(ctmp), len(tmp))
            if (ctmp(i) == c_null_char) exit
            tmp(i:i) = ctmp(i)
        end do
    end subroutine temp_path_string

    subroutine remove_temp(tmp)
        use fo_fs, only: fs_remove_file
        character(len=*), intent(in) :: tmp
        if (len_trim(tmp) > 0) call fs_remove_file(trim(tmp))
    end subroutine remove_temp

    logical function rename_file(src, dst)
        use fo_fs, only: fs_rename
        character(len=*), intent(in) :: src, dst
        character(len=8) :: fail_publish
        integer :: rc, env_status

        !! Narrow fault-injection seam used by test_stat_memo to verify that a
        !! fully written temporary is discarded while dirty state is retained.
        fail_publish = ''
        call get_environment_variable('FO_STAT_MEMO_TEST_FAIL_RENAME', &
            fail_publish, status=env_status)
        if (env_status == 0) then
            if (trim(fail_publish) == '1') then
                rename_file = .false.
                return
            end if
        end if
        rc = fs_rename(src, dst)
        rename_file = rc == 0
    end function rename_file

end module fo_stat_memo
