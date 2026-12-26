module fo_fs
    !! Shell-free filesystem operations on fortstd's system interface, never
    !! execute_command_line, so nothing forks /bin/sh and nothing is corrupted
    !! from an OpenMP region.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char, &
        c_long_long
    use fortstd_containers, only: sort_index
    use fortstd_hash, only: fnv1a_string
    use fortstd_status, only: status_t, STD_ERR_NOT_FOUND, STD_ERR_EXISTS
    use fortstd_string, only: string_list_t
    use fortstd_system
    implicit none
    private

    public :: fs_remove_tree, fs_remove_file, fs_make_dir, fs_dir_entry_count
    public :: fs_delete_suffix, fs_append_file, fs_write_text
    public :: fs_collect_files, fs_collect_mod_dirs
    public :: fs_mkdir_excl, fs_sleep_ms, fs_pid_alive, fs_lock_stale
    public :: fs_copy_exec, fs_copy_mode, fs_rename, fs_stat, fs_stat_key, fs_identity
    public :: fs_tree_fingerprint, fs_touch_if_older, fs_dir_trim_lru
    public :: fs_realpath, fs_find_executable, fs_canonical_path
    public :: fs_collect_git_checkouts, fs_archive_matches
    public :: fs_is_windows, fs_os_name, fs_native_path, fs_path_root_len
    public :: fs_temporary_directory
    public :: fs_path_is_absolute, fs_path_has_drive, fs_parent_path

    interface
        integer(c_int) function fo_c_pid_alive(pid) &
                bind(C, name='fo_c_pid_alive')
            import :: c_int
            integer(c_int), value :: pid
        end function fo_c_pid_alive
    end interface

    integer(c_long_long), parameter :: SECOND = 1000000000_c_long_long

contains

    subroutine fs_os_name(name)
        !! linux, macos or windows, empty on every other system.
        character(len=:), allocatable, intent(out) :: name
        name = trim(system_name())
    end subroutine fs_os_name

    logical function fs_is_windows() result(windows)
        windows = system_name() == 'windows'
    end function fs_is_windows

    function fs_native_path(path) result(native)
        !! Keep native drive/UNC paths; POSIX backslashes remain filename bytes.
        character(len=*), intent(in) :: path
        character(len=len_trim(path)) :: native
        integer :: i

        native = trim(path)
        if (.not. fs_is_windows()) return
        do i = 1, len(native)
            if (native(i:i) == achar(92)) native(i:i) = '/'
        end do
    end function fs_native_path

    logical function fs_path_has_drive(path) result(drive)
        character(len=*), intent(in) :: path
        integer :: code

        drive = .false.
        if (.not. fs_is_windows()) return
        if (len_trim(path) < 2) return
        if (path(2:2) /= ':') return
        code = iachar(path(1:1))
        drive = (code >= iachar('A') .and. code <= iachar('Z')) .or. &
            (code >= iachar('a') .and. code <= iachar('z'))
    end function fs_path_has_drive

    integer function fs_path_root_len(path) result(root)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: native
        integer :: server, share

        native = fs_native_path(path)
        root = 0
        if (len(native) == 0) return
        if (native(1:1) == '/') root = 1
        if (.not. fs_is_windows()) return
        if (fs_path_has_drive(native)) then
            root = 2
            if (len(native) >= 3) then
                if (native(3:3) == '/') root = 3
            end if
            return
        end if
        if (len(native) < 2) return
        if (native(:2) /= '//') return
        root = 2
        server = index(native(3:), '/')
        if (server <= 1) return
        server = server + 2
        if (server >= len(native)) return
        share = index(native(server + 1:), '/')
        if (share == 1) return
        root = len(native)
        if (share > 0) root = server + share
    end function fs_path_root_len

    logical function fs_path_is_absolute(path) result(absolute)
        character(len=*), intent(in) :: path
        integer :: root

        root = fs_path_root_len(path)
        absolute = root > 0
        if (fs_is_windows()) absolute = root >= 3
    end function fs_path_is_absolute

    subroutine fs_parent_path(path, parent)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: parent
        character(len=:), allocatable :: native
        integer :: n, root, slash

        native = fs_native_path(path)
        root = fs_path_root_len(native)
        n = len(native)
        do while (n > max(1, root))
            if (native(n:n) /= '/') exit
            n = n - 1
        end do
        native = native(:n)
        if (n <= root) then
            parent = native
            return
        end if
        slash = index(native, '/', back=.true.)
        parent = '.'
        if (root > 0 .or. slash > 1) parent = native(:max(root, slash - 1))
    end subroutine fs_parent_path

    subroutine fs_remove_tree(path, ierr)
        !! Recursive delete (rm -rf). Missing path is success.
        character(len=*), intent(in) :: path
        integer, intent(out), optional :: ierr
        type(status_t) :: status
        if (present(ierr)) ierr = 0
        if (len_trim(path) == 0) return
        call folder_remove_tree(trim(path), status)
        if (present(ierr) .and. .not. status%ok()) ierr = -1
    end subroutine fs_remove_tree

    subroutine fs_remove_file(path)
        !! Delete one file (rm -f). Missing file is success.
        character(len=*), intent(in) :: path
        type(status_t) :: status
        if (len_trim(path) > 0) call file_remove(trim(path), status)
    end subroutine fs_remove_file

    subroutine fs_make_dir(path, ierr)
        !! Create path and missing parents (mkdir -p).
        character(len=*), intent(in) :: path
        integer, intent(out), optional :: ierr
        type(status_t) :: status
        if (present(ierr)) ierr = 0
        if (len_trim(path) == 0) return
        call folder_create(trim(path), status, parents=.true.)
        if (present(ierr) .and. .not. status%ok()) ierr = -1
    end subroutine fs_make_dir

    integer function fs_dir_entry_count(path) result(count)
        !! Entries in directory path excluding . and .., or -1 if unreadable.
        character(len=*), intent(in) :: path
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        call folder_list(trim(path), names, kinds, status)
        count = merge(names%n, -1, status%ok())
    end function fs_dir_entry_count

    recursive subroutine fs_delete_suffix(root, suffix, recursive)
        !! Delete files under root whose name ends with suffix (find -delete).
        character(len=*), intent(in) :: root, suffix
        logical, intent(in) :: recursive
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        character(len=:), allocatable :: child
        integer :: i

        if (len_trim(root) == 0 .or. len_trim(suffix) == 0) return
        call folder_list(trim(root), names, kinds, status)
        do i = 1, names%n
            child = trim(root)//'/'//names%items(i)%s
            if (kinds(i) == KIND_FOLDER) then
                if (recursive) call fs_delete_suffix(child, suffix, recursive)
            else if (has_suffix(names%items(i)%s, trim(suffix))) then
                call file_remove(child, status)
            end if
        end do
    end subroutine fs_delete_suffix

    pure logical function has_suffix(name, suffix)
        character(len=*), intent(in) :: name, suffix
        has_suffix = .false.
        if (len(name) >= len(suffix)) &
            has_suffix = name(len(name) - len(suffix) + 1:) == suffix
    end function has_suffix

    subroutine fs_append_file(src, dst)
        !! Append src onto dst (cat src >> dst).
        character(len=*), intent(in) :: src, dst
        character(len=:), allocatable :: text
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status

        call file_read_all(trim(src), text, status)
        if (.not. status%ok()) return
        call file_open(file, trim(dst), OPEN_WRITE, status, CREATE_IF_MISSING)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        if (status%ok()) call file_write_at(file, info%size, text, &
            len(text, c_long_long), status)
        call file_close(file, status)
    end subroutine fs_append_file

    subroutine fs_write_text(path, text)
        !! Write a single line of text to path, replacing it (printf text > path).
        character(len=*), intent(in) :: path, text
        integer :: u, ios
        open (newunit=u, file=trim(path), status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) return
        write (u, '(a)') text
        close (u)
    end subroutine fs_write_text

    subroutine fs_collect_files(root, infix, suffix, path_needle, items, &
            n_items, recursive, ierr, reject_aliases)
        !! Collect regular files under root whose basename contains infix and
        !! ends with suffix and whose directory contains path_needle, into items
        !! (each a full path). Recurses unless recursive is .false. ierr is 1
        !! for a failed listing and 2 for a symbolic link with reject_aliases.
        character(len=*), intent(in) :: root, infix, suffix, path_needle
        character(len=*), allocatable, intent(inout) :: items(:)
        integer, intent(out) :: n_items
        logical, intent(in), optional :: recursive, reject_aliases
        integer, intent(out), optional :: ierr
        type(string_list_t) :: found
        type(file_info_t) :: info
        type(status_t) :: status
        logical :: descend, strict
        integer :: failure

        descend = .true.
        if (present(recursive)) descend = recursive
        strict = .false.
        if (present(reject_aliases)) strict = reject_aliases
        failure = 0
        if (strict .and. len_trim(root) > 0) then
            call file_info(trim(root), info, status, follow=.false.)
            if (.not. status%ok() .and. status%code /= STD_ERR_NOT_FOUND) failure = 1
            if (info%kind == KIND_LINK) failure = 2
        end if
        if (failure == 0 .and. len_trim(root) > 0) call collect_files(trim(root), &
            trim(infix), trim(suffix), trim(path_needle), descend, strict, found, failure)
        if (failure /= 0) found%n = 0
        if (present(ierr)) ierr = failure
        call sorted_items(found, items, n_items)
    end subroutine fs_collect_files

    recursive subroutine collect_files(root, infix, suffix, path_needle, descend, &
            strict, found, failure)
        character(len=*), intent(in) :: root, infix, suffix, path_needle
        logical, intent(in) :: descend, strict
        type(string_list_t), intent(inout) :: found
        integer, intent(inout) :: failure
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        logical :: wanted
        integer :: i

        call folder_list(root, names, kinds, status)
        if (.not. status%ok()) then
            ! A name that is there but no directory is also "not found".
            if (status%code /= STD_ERR_NOT_FOUND .or. file_exists(root)) failure = 1
            return
        end if
        ! A compiler name may also be part of a source name, so the needle counts
        ! only in the directory.
        wanted = index(root//'/', path_needle) > 0
        do i = 1, names%n
            select case (kinds(i))
            case (KIND_LINK)
                if (strict) failure = 2
            case (KIND_FOLDER)
                if (descend) call collect_files(root//'/'//names%items(i)%s, infix, &
                    suffix, path_needle, descend, strict, found, failure)
            case (KIND_FILE)
                if (wanted .and. index(names%items(i)%s, infix) > 0 .and. &
                    has_suffix(names%items(i)%s, suffix)) &
                    call found%push(root//'/'//names%items(i)%s)
            end select
            if (failure /= 0) return
        end do
    end subroutine collect_files

    subroutine fs_collect_git_checkouts(root, items, n_items, ok)
        !! Immediate children of root that have a .git directory or file (the
        !! latter in a linked worktree).
        character(len=*), intent(in) :: root
        character(len=*), allocatable, intent(inout) :: items(:)
        integer, intent(out) :: n_items
        logical, intent(out) :: ok
        type(string_list_t) :: names, found
        integer, allocatable :: kinds(:)
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: child
        integer :: i

        call folder_list(trim(root), names, kinds, status)
        ok = status%ok() .or. (status%code == STD_ERR_NOT_FOUND .and. len_trim(root) > 0)
        do i = 1, names%n
            if (.not. ok) exit
            if (kinds(i) /= KIND_FOLDER) cycle
            child = trim(root)//'/'//names%items(i)%s
            call file_info(child//'/.git', info, status, follow=.false.)
            if (status%code == STD_ERR_NOT_FOUND) cycle
            ok = status%ok() .and. len(child) < len(items)
            if (info%kind == KIND_FOLDER .or. info%kind == KIND_FILE) call found%push(child)
        end do
        if (.not. ok) found%n = 0
        call sorted_items(found, items, n_items)
    end subroutine fs_collect_git_checkouts

    function fs_mkdir_excl(path) result(state)
        !! Atomic exclusive mkdir used as a lock: 0 created, 1 already existed,
        !! -1 error.
        character(len=*), intent(in) :: path
        integer :: state
        type(status_t) :: status
        call folder_create(trim(path), status)
        state = 0
        if (.not. status%ok()) state = merge(1, -1, status%code == STD_ERR_EXISTS)
    end function fs_mkdir_excl

    subroutine fs_sleep_ms(ms)
        !! Sleep for ms milliseconds without a shell.
        integer, intent(in) :: ms
        call time_sleep(int(ms, c_long_long)*1000000_c_long_long)
    end subroutine fs_sleep_ms

    logical function fs_pid_alive(pid)
        !! True if a process with this pid currently exists (kill -0).
        integer, intent(in) :: pid
        fs_pid_alive = fo_c_pid_alive(int(pid, c_int)) /= 0
    end function fs_pid_alive

    logical function fs_lock_stale(lock_dir, max_age) result(stale)
        !! True when the owner of an fs_mkdir_excl lock is gone: the pid in
        !! lock_dir/pid names no running process, or there is no pid and the
        !! lock is older than max_age seconds (its owner died between creating
        !! it and writing the pid). The age is read on the lock's filesystem
        !! clock, from a probe file written beside it.
        character(len=*), intent(in) :: lock_dir
        integer, intent(in) :: max_age
        integer(c_long_long) :: born, now, bytes
        integer :: u, ios, owner
        logical :: ok

        stale = .false.
        open (newunit=u, file=trim(lock_dir)//'/pid', status='old', action='read', &
            iostat=ios)
        if (ios == 0) then
            read (u, *, iostat=ios) owner
            close (u)
            if (ios == 0 .and. owner > 0) then
                stale = .not. fs_pid_alive(owner)
                return
            end if
        end if
        call fs_stat(trim(lock_dir), born, bytes, ok)
        if (.not. ok) return
        call fs_write_text(trim(lock_dir)//'.clock', '')
        call fs_stat(trim(lock_dir)//'.clock', now, bytes, ok)
        call fs_remove_file(trim(lock_dir)//'.clock')
        if (.not. ok) return
        stale = now - born > int(max_age, c_long_long)*1000000000_c_long_long
    end function fs_lock_stale

    integer function fs_copy_exec(src, dst) result(rc)
        !! Replace dst by src and make it executable (0755). 0 on success.
        character(len=*), intent(in) :: src, dst
        type(status_t) :: status
        call file_copy(trim(src), trim(dst), status)
        if (status%ok()) call file_set_permissions(trim(dst), int(o'755'), status)
        rc = merge(0, -1, status%ok())
    end function fs_copy_exec

    integer function fs_copy_mode(src, dst) result(rc)
        character(len=*), intent(in) :: src, dst
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(src), info, status)
        if (status%ok()) call file_set_permissions(trim(dst), info%permissions, status)
        rc = merge(0, -1, status%ok())
    end function fs_copy_mode

    logical function fs_archive_matches(archive, objects) result(matches)
        !! The archive's members are exactly these objects, by basename and bytes.
        !! Reads System V/GNU and BSD archives, so no `ar t` and `ar x` is started.
        character(len=*), intent(in) :: archive, objects(:)
        integer(c_long_long), parameter :: HEADER = 60
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: names, name
        character(len=60) :: head
        integer(c_long_long) :: at, size_, content, got, k
        logical :: matched(size(objects))
        integer :: i, ios

        matches = .false.
        if (size(objects) < 1) return
        call file_open(file, trim(archive), OPEN_READ, status)
        if (.not. status%ok()) return
        call file_info(file, info, status)
        matched = .false.
        names = ''
        call file_read_at(file, 0_c_long_long, head, 8_c_long_long, got, status)
        at = 8
        ios = merge(0, 1, status%ok() .and. got == 8 .and. head(1:8) == '!<arch>'//achar(10))
        do while (ios == 0 .and. at < info%size)
            ios = 1
            call file_read_at(file, at, head, HEADER, got, status)
            if (got /= HEADER .or. head(59:60) /= '`'//achar(10)) exit
            read (head(49:58), *, iostat=ios) size_
            if (ios /= 0) exit
            ios = 1
            at = at + HEADER
            content = at
            if (size_ < 0 .or. at + size_ > info%size) exit
            at = at + size_ + modulo(size_, 2_c_long_long)
            name = trim(head(1:16))
            if (name == '//') then
                call read_part(content, size_, names)
                ios = 0
                cycle
            else if (index(name, '#1/') == 1) then
                ! BSD puts a long name before the content.
                read (name(4:), *, iostat=ios) k
                if (ios /= 0) exit
                ios = 1
                if (k <= 0 .or. k > size_) exit
                call read_part(content, k, name)
                if (index(name, c_null_char) > 0) name = name(:index(name, c_null_char) - 1)
                content = content + k
                size_ = size_ - k
            else if (len(name) > 1 .and. name(1:1) == '/' .and. &
                    verify(name(2:), '0123456789') == 0) then
                ! GNU gives the place of a long name in the member "//".
                read (name(2:), *, iostat=ios) k
                if (ios /= 0) exit
                ios = 1
                if (k >= len(names)) exit
                i = index(names(k + 1:), achar(10))
                if (i == 0) i = int(len(names) - k) + 1
                name = names(k + 1:k + i - 1)
                if (has_suffix(name, '/')) name = name(:len(name) - 1)
            else if (name /= '/' .and. name /= '/SYM64/' .and. has_suffix(name, '/')) then
                name = name(:len(name) - 1)
            end if
            ios = 0
            if (is_index(name)) cycle
            ios = 1
            do i = 1, size(objects)
                if (matched(i)) cycle
                if (objects(i)(index(objects(i), '/', back=.true.) + 1:) /= name) cycle
                matched(i) = same_bytes(trim(objects(i)))
                if (.not. matched(i)) cycle
                ios = 0
                exit
            end do
        end do
        call file_close(file, status)
        matches = ios == 0 .and. all(matched)

    contains

        subroutine read_part(offset, n, text)
            integer(c_long_long), intent(in) :: offset, n
            character(len=:), allocatable, intent(out) :: text
            allocate (character(len=n) :: text)
            call file_read_at(file, offset, text, n, got, status)
            if (got /= n) text = ''
        end subroutine read_part

        logical function is_index(member)
            character(len=*), intent(in) :: member
            is_index = member == '/' .or. member == '/SYM64/' .or. &
                index(member, '__.SYMDEF') == 1
        end function is_index

        logical function same_bytes(path)
            character(len=*), intent(in) :: path
            type(file_t) :: object
            type(file_info_t) :: other
            character(len=65536) :: a, b
            integer(c_long_long) :: done, part, got_b

            same_bytes = .false.
            call file_open(object, path, OPEN_READ, status)
            if (.not. status%ok()) return
            call file_info(object, other, status)
            done = 0
            do while (other%size == size_ .and. done < size_)
                part = min(size_ - done, len(a, c_long_long))
                call file_read_at(file, content + done, a, part, got, status)
                call file_read_at(object, done, b, part, got_b, status)
                if (got /= part .or. got_b /= part) exit
                if (a(:part) /= b(:part)) exit
                done = done + part
            end do
            same_bytes = other%size == size_ .and. done == size_
            call file_close(object, status)
        end function same_bytes

    end function fs_archive_matches

    integer function fs_rename(src, dst) result(rc)
        !! Atomic rename src to dst. 0 on success.
        character(len=*), intent(in) :: src, dst
        type(status_t) :: status
        call name_rename(trim(src), trim(dst), status)
        rc = merge(0, -1, status%ok())
    end function fs_rename

    subroutine fs_stat(path, mtime_ns, size, ok)
        !! Filesystem fingerprint of path: nanosecond mtime and byte size.
        !! ok is .false. if the path does not exist or cannot be stat'd.
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: mtime_ns, size
        logical, intent(out) :: ok
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        ok = status%ok()
        mtime_ns = info%modified
        size = info%size
    end subroutine fs_stat

    integer function fs_stat_key(path, mtime_ns, ctime_ns, size, device, inode) &
            result(rc)
        !! Everything that tells a rewritten file from the old one. ctime moves
        !! even if mtime is set back. 0 on success.
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: mtime_ns, ctime_ns, size, device, inode
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        mtime_ns = info%modified
        ctime_ns = info%changed
        size = info%size
        device = info%device
        inode = info%id
        rc = merge(0, -1, status%ok())
    end function fs_stat_key

    subroutine fs_touch_if_older(path, min_age)
        !! Set the mtime of a cache file to now when it is older than min_age
        !! seconds, marking it as recently used for fs_dir_trim_lru.
        character(len=*), intent(in) :: path
        integer, intent(in) :: min_age
        type(file_info_t) :: info
        type(status_t) :: status
        integer(c_long_long) :: now

        call file_info(trim(path), info, status)
        if (.not. status%ok()) return
        now = time_now()
        if (info%modified <= now .and. now - info%modified < min_age*SECOND) return
        call file_set_modified(trim(path), now, status)
    end subroutine fs_touch_if_older

    integer function fs_dir_trim_lru(dir, max_bytes, period) result(removed)
        !! Bound a flat cache directory to max_bytes (least recently used
        !! files go first, down to 80 %), at most once per period seconds, which
        !! the time of <dir>/.trim-stamp tells. Temporaries ("*.tmp-*",
        !! "*.tmp.*") go after an hour. No lock: concurrent trimmers and writers
        !! only lose cache entries, and every reader treats a removed file as a
        !! miss. Returns the number of removed files or a negative error number.
        character(len=*), intent(in) :: dir
        integer(c_long_long), intent(in) :: max_bytes
        integer, intent(in) :: period
        type(string_list_t) :: names
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status
        integer, allocatable :: kinds(:), kept(:), order(:)
        integer(c_long_long), allocatable :: used(:), bytes(:)
        integer(c_long_long) :: now, total
        character(len=:), allocatable :: stamp
        integer :: i, k, n

        removed = 0
        if (len_trim(dir) == 0 .or. max_bytes <= 0) return
        stamp = trim(dir)//'/.trim-stamp'
        now = time_now()
        call file_info(stamp, info, status)
        if (status%ok() .and. info%modified <= now .and. &
            now - info%modified < period*SECOND) return
        call file_open(file, stamp, OPEN_WRITE, status, CREATE_IF_MISSING)
        if (status%ok()) then
            call file_close(file, status)
            call file_set_modified(stamp, now, status)
            call folder_list(trim(dir), names, kinds, status)
        end if
        if (.not. status%ok()) then
            removed = -max(1, status%system_error)
            return
        end if
        allocate (kept(names%n), used(names%n), bytes(names%n))
        n = 0
        total = 0
        do i = 1, names%n
            if (kinds(i) /= KIND_FILE .or. names%items(i)%s(1:1) == '.') cycle
            call file_info(trim(dir)//'/'//names%items(i)%s, info, status)
            if (.not. status%ok()) cycle
            if (index(names%items(i)%s, '.tmp-') > 0 .or. &
                index(names%items(i)%s, '.tmp.') > 0) then
                if (info%modified > now - 3600*SECOND) cycle
                call file_remove(trim(dir)//'/'//names%items(i)%s, status)
                if (status%ok()) removed = removed + 1
                cycle
            end if
            n = n + 1
            kept(n) = i
            used(i) = info%modified
            bytes(i) = info%size
            total = total + info%size
        end do
        if (total <= max_bytes) return
        call sort_index(used(kept(:n)), order)
        do k = 1, n
            if (total <= max_bytes/5*4) exit
            i = kept(order(k))
            call file_remove(trim(dir)//'/'//names%items(i)%s, status)
            if (status%ok()) removed = removed + 1
            if (.not. status%ok() .and. status%code /= STD_ERR_NOT_FOUND) then
                removed = -max(1, status%system_error)
                return
            end if
            total = total - bytes(i)
        end do
    end function fs_dir_trim_lru

    subroutine fs_identity(path, device, inode, ok)
        !! Return the filesystem device and inode for a path.
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: device, inode
        logical, intent(out) :: ok
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(trim(path), info, status)
        ok = status%ok()
        device = info%device
        inode = info%id
    end subroutine fs_identity

    subroutine fs_tree_fingerprint(path, input_mode, sum, mixed, count, ok)
        !! Order-independent fingerprint of every regular file below path. Input
        !! mode ignores generated trees too, hidden ones such as build/fo/.lock
        !! never count.
        character(len=*), intent(in) :: path
        logical, intent(in) :: input_mode
        integer(c_long_long), intent(out) :: sum, mixed, count
        logical, intent(out) :: ok
        type(file_info_t) :: info
        type(status_t) :: status

        sum = 0_c_long_long
        mixed = 0_c_long_long
        count = 0_c_long_long
        call file_info(trim(path), info, status)
        ok = status%ok()
        if (.not. ok) return
        if (info%kind == KIND_FILE) then
            call add_file(trim(path), info, sum, mixed, count)
        else
            call add_tree(trim(path), input_mode, .true., sum, mixed, count, ok)
        end if
    end subroutine fs_tree_fingerprint

    recursive subroutine add_tree(root, input_mode, top, sum, mixed, count, ok)
        character(len=*), intent(in) :: root
        logical, intent(in) :: input_mode, top
        integer(c_long_long), intent(inout) :: sum, mixed, count
        logical, intent(inout) :: ok
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(file_info_t) :: info
        type(status_t) :: status
        integer :: i

        call folder_list(root, names, kinds, status)
        ok = status%ok()
        do i = 1, names%n
            if (.not. ok) return
            if (names%items(i)%s(1:1) == '.') cycle
            if (input_mode) then
                select case (names%items(i)%s)
                case ('node_modules', 'venv', '__pycache__', 'site-packages')
                    cycle
                case ('build')
                    if (top .and. kinds(i) == KIND_FOLDER) cycle
                end select
            end if
            if (kinds(i) == KIND_FOLDER) then
                call add_tree(root//'/'//names%items(i)%s, input_mode, .false., &
                    sum, mixed, count, ok)
            else if (kinds(i) == KIND_FILE) then
                call file_info(root//'/'//names%items(i)%s, info, status)
                if (status%ok()) call add_file(root//'/'//names%items(i)%s, info, &
                    sum, mixed, count)
            end if
        end do
    end subroutine add_tree

    subroutine add_file(path, info, sum, mixed, count)
        character(len=*), intent(in) :: path
        type(file_info_t), intent(in) :: info
        integer(c_long_long), intent(inout) :: sum, mixed, count
        integer(c_long_long) :: item
        character(len=24) :: state

        state = transfer([info%modified, info%changed, info%size], state)
        item = fnv1a_string(path//state)
        sum = sum + item
        mixed = ieor(mixed, ishftc(item, int(iand(item, 31_c_long_long))))
        count = count + 1
    end subroutine add_file

    subroutine fs_realpath(path, resolved, ok)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: resolved
        logical, intent(out) :: ok
        character(len=:), allocatable :: whole
        type(status_t) :: status

        call name_resolve(trim(path), whole, status)
        ok = status%ok() .and. len(whole) < len(resolved)
        resolved = ''
        if (ok) resolved(:len(whole)) = fs_native_path(whole)
    end subroutine fs_realpath

    subroutine fs_temporary_directory(path)
        !! /var/tmp instead of /tmp, which is often in main memory.
        character(len=:), allocatable, intent(out) :: path
        if (fs_is_windows()) then
            call folder_temporary(path)
        else
            path = '/var/tmp'
        end if
    end subroutine fs_temporary_directory

    function fs_canonical_path(path) result(canonical)
        !! The physical spelling of path (symlinks such as /var -> /private/var
        !! resolved), or path itself when it cannot be resolved. Entry points
        !! use it once so every downstream path agrees on one spelling.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: canonical
        character(len=4096) :: resolved
        logical :: ok

        call fs_realpath(path, resolved, ok)
        if (ok .and. len_trim(resolved) > 0) then
            canonical = trim(resolved)
        else
            canonical = path
        end if
    end function fs_canonical_path

    subroutine fs_find_executable(command, path, ok)
        character(len=*), intent(in) :: command
        character(len=*), intent(out) :: path
        logical, intent(out) :: ok
        character(len=:), allocatable :: found
        type(status_t) :: status

        path = ''
        call program_find(trim(command), found, status)
        ok = status%ok()
        if (ok) call fs_realpath(found, path, ok)
    end subroutine fs_find_executable

    subroutine fs_collect_mod_dirs(root, items, n_items)
        !! Recursively collect unique parent directories of *.mod files under
        !! root. Replaces `find -name '*.mod' -printf '%h\n' | sort -u`.
        character(len=*), intent(in) :: root
        character(len=*), allocatable, intent(inout) :: items(:)
        integer, intent(out) :: n_items
        type(string_list_t) :: found

        if (len_trim(root) > 0) call collect_mod_dirs(trim(root), found)
        call sorted_items(found, items, n_items)
    end subroutine fs_collect_mod_dirs

    recursive subroutine collect_mod_dirs(root, found)
        character(len=*), intent(in) :: root
        type(string_list_t), intent(inout) :: found
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        type(status_t) :: status
        logical :: here
        integer :: i

        call folder_list(root, names, kinds, status)
        here = .false.
        do i = 1, names%n
            if (kinds(i) == KIND_FOLDER) then
                call collect_mod_dirs(root//'/'//names%items(i)%s, found)
            else
                here = here .or. has_suffix(names%items(i)%s, '.mod')
            end if
        end do
        if (here) call found%push(root)
    end subroutine collect_mod_dirs

    subroutine sorted_items(found, items, n_items)
        type(string_list_t), intent(in) :: found
        character(len=*), allocatable, intent(inout) :: items(:)
        integer, intent(out) :: n_items
        integer :: i

        n_items = found%n
        if (allocated(items)) deallocate (items)
        allocate (items(n_items))
        do i = 1, n_items
            items(i) = found%items(i)%s
        end do
        call sort_items(items, n_items)
    end subroutine sorted_items

    subroutine sort_items(items, n)
        !! Stable lexical sort so collected file lists are deterministic, the
        !! way `find | sort` was, keeping cache keys and link order stable.
        character(len=*), intent(inout) :: items(:)
        integer, intent(in) :: n
        integer :: i, j
        character(len=len(items)) :: tmp

        do i = 2, n
            tmp = items(i)
            j = i - 1
            do while (j >= 1)
                if (llt(trim(tmp), trim(items(j)))) then
                    items(j + 1) = items(j)
                    j = j - 1
                else
                    exit
                end if
            end do
            items(j + 1) = tmp
        end do
    end subroutine sort_items

    ! For the C sources of fo. They return 0 or the number of the system error.

    integer(c_int) function fo_f_remove_tree(path) bind(C, name='fo_f_remove_tree') &
            result(number)
        character(kind=c_char), intent(in) :: path(*)
        type(status_t) :: status
        call folder_remove_tree(text_of(path), status)
        number = number_of(status)
    end function fo_f_remove_tree

    integer(c_int) function fo_f_make_dir(path) bind(C, name='fo_f_make_dir') &
            result(number)
        character(kind=c_char), intent(in) :: path(*)
        type(status_t) :: status
        call folder_create(text_of(path), status, parents=.true.)
        number = number_of(status)
    end function fo_f_make_dir

    subroutine fo_c_touch_if_older(path, min_age) bind(C, name='fo_c_touch_if_older')
        character(kind=c_char), intent(in) :: path(*)
        integer(c_int), value :: min_age
        call fs_touch_if_older(text_of(path), int(min_age))
    end subroutine fo_c_touch_if_older

    pure integer(c_int) function number_of(status) result(number)
        type(status_t), intent(in) :: status
        number = 0
        if (.not. status%ok()) number = int(max(1, status%system_error), c_int)
    end function number_of

    pure integer function length_of(path) result(n)
        character(kind=c_char), intent(in) :: path(*)
        n = 0
        do while (path(n + 1) /= c_null_char)
            n = n + 1
        end do
    end function length_of

    pure function text_of(path) result(text)
        character(kind=c_char), intent(in) :: path(*)
        character(len=length_of(path)) :: text
        integer :: i
        do i = 1, len(text)
            text(i:i) = path(i)
        end do
    end function text_of

end module fo_fs
