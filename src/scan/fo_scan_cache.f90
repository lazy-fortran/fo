module fo_scan_cache
    use fo_scan_types, only: scan_unit_t, MAX_NAME, MAX_PATH
    use fo_fs, only: fs_make_dir, fs_rename, fs_stat, fs_touch_if_older, &
        fs_dir_trim_lru
    use fo_cache, only: cache_env_size
    use fo_util, only: make_sibling_tmpfile, delete_tmpfile
    use fortstd_hash, only: fnv1a_string
    use, intrinsic :: iso_c_binding, only: c_long_long
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    character(len=16), parameter :: CACHE_MAGIC = 'fo-scan-v8'
    !! FO_SCAN_CACHE_MAX_SIZE bounds scan/v1 (default 1G, 0 = no bound);
    !! saves trim it at most every TRIM_PERIOD seconds, and loads that hit
    !! refresh the file mtime at most every TOUCH_AGE seconds.
    integer, parameter :: TRIM_PERIOD = 300, TOUCH_AGE = 3600

    public :: scan_cache_load, scan_cache_load_trusted, scan_cache_save

contains

    subroutine scan_cache_load(root, paths, units, hit)
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: paths(:)
        type(scan_unit_t), intent(out) :: units(:)
        logical, intent(out) :: hit

        character(len=MAX_PATH) :: file, stored_root, stored_path
        character(len=16) :: magic
        integer(c_long_long) :: stored_mtime, stored_size, mtime, bytes
        integer :: u, ios, i, n_stored
        logical :: ok

        hit = .false.
        call cache_file(root, file)
        if (len_trim(file) == 0) return
        open (newunit=u, file=trim(file), access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u, iostat=ios) magic, stored_root, n_stored
        if (ios /= 0 .or. magic /= CACHE_MAGIC .or. &
            trim(stored_root) /= trim(root) .or. n_stored /= size(paths)) then
            close (u)
            return
        end if
        do i = 1, size(paths)
            read (u, iostat=ios) stored_path, stored_mtime, stored_size
            if (ios == 0) call read_scan_unit(u, units(i), ios)
            if (ios /= 0 .or. trim(stored_path) /= trim(paths(i))) then
                close (u)
                return
            end if
            call fs_stat(paths(i), mtime, bytes, ok)
            if (.not. ok) then
                close (u)
                return
            end if
            if (mtime /= stored_mtime .or. bytes /= stored_size) then
                close (u)
                return
            end if
        end do
        close (u)
        hit = .true.
        call fs_touch_if_older(file, TOUCH_AGE)
        call trim_cache(file)
    end subroutine scan_cache_load

    subroutine scan_cache_load_trusted(root, units, hit)
        !! Load a scan after a caller has independently validated the complete
        !! source tree (the warm build stamp does this). This avoids enumerating
        !! the directory a second time on the warm test path.
        character(len=*), intent(in) :: root
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        logical, intent(out) :: hit

        character(len=MAX_PATH) :: file, stored_root, stored_path
        character(len=16) :: magic
        integer(c_long_long) :: stored_mtime, stored_size
        integer :: u, ios, i, n_stored

        hit = .false.
        allocate (units(0))
        call cache_file(root, file)
        if (len_trim(file) == 0) return
        open (newunit=u, file=trim(file), access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u, iostat=ios) magic, stored_root, n_stored
        if (ios /= 0 .or. magic /= CACHE_MAGIC .or. &
            trim(stored_root) /= trim(root) .or. n_stored < 0 .or. &
            int(n_stored, c_long_long)*MAX_PATH > file_bytes(u)) then
            close (u)
            return
        end if
        deallocate (units)
        allocate (units(n_stored))
        do i = 1, n_stored
            read (u, iostat=ios) stored_path, stored_mtime, stored_size
            if (ios == 0) call read_scan_unit(u, units(i), ios)
            if (ios /= 0) then
                close (u)
                deallocate (units)
                allocate (units(0))
                return
            end if
        end do
        close (u)
        hit = .true.
        call fs_touch_if_older(file, TOUCH_AGE)
        call trim_cache(file)
    end subroutine scan_cache_load_trusted

    subroutine scan_cache_save(root, paths, units)
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: paths(:)
        type(scan_unit_t), intent(in) :: units(:)

        character(len=MAX_PATH) :: file, tmpfile, stored_root, stored_path
        integer(c_long_long) :: mtime, bytes
        integer :: u, ios, i, rc
        logical :: ok

        if (size(paths) /= size(units)) return
        call cache_file(root, file)
        if (len_trim(file) == 0) return
        call make_sibling_tmpfile(file, tmpfile)
        open (newunit=u, file=trim(tmpfile), access='stream', form='unformatted', &
            status='replace', action='write', iostat=ios)
        if (ios /= 0) return
        stored_root = root
        write (u, iostat=ios) CACHE_MAGIC, stored_root, size(paths)
        if (ios /= 0) then
            close (u)
            call delete_tmpfile(tmpfile)
            return
        end if
        do i = 1, size(paths)
            call fs_stat(paths(i), mtime, bytes, ok)
            if (.not. ok) then
                close (u)
                call delete_tmpfile(tmpfile)
                return
            end if
            stored_path = paths(i)
            write (u, iostat=ios) stored_path, mtime, bytes
            if (ios == 0) call write_scan_unit(u, units(i), ios)
            if (ios /= 0) then
                close (u)
                call delete_tmpfile(tmpfile)
                return
            end if
        end do
        close (u)
        rc = fs_rename(tmpfile, file)
        if (rc /= 0) call delete_tmpfile(tmpfile)
        call trim_cache(file)
    end subroutine scan_cache_save

    subroutine trim_cache(file)
        !! Keep scan/v1 under FO_SCAN_CACHE_MAX_SIZE. Removing another root's
        !! scan only costs that root a rescan.
        character(len=*), intent(in) :: file
        integer(c_long_long) :: max_bytes
        integer(int64) :: limit
        integer :: slash, removed
        logical :: ok

        limit = 1024_int64**3
        call cache_env_size('FO_SCAN_CACHE_MAX_SIZE', limit, ok)
        if (limit <= 0_int64) return
        slash = index(file, '/', back=.true.)
        if (slash <= 1) return
        max_bytes = int(limit, c_long_long)
        removed = fs_dir_trim_lru(file(:slash - 1), max_bytes, TRIM_PERIOD)
    end subroutine trim_cache

    subroutine write_scan_unit(unit, record, ios)
        integer, intent(in) :: unit
        type(scan_unit_t), intent(in) :: record
        integer, intent(out) :: ios
        integer :: n_modules

        n_modules = 0
        if (allocated(record%additional_modules)) &
            n_modules = size(record%additional_modules)
        write(unit, iostat=ios) record%filename, record%module_name, &
            record%program_name, record%is_program, record%is_test, &
            record%has_other_units, &
            record%source_line, record%source_column, record%n_deps, n_modules
        if (ios /= 0) return
        if (n_modules > 0) write (unit, iostat=ios) record%additional_modules
        if (ios /= 0 .or. record%n_deps == 0) return
        write(unit, iostat=ios) record%deps(:record%n_deps), &
            record%dependency_lines(:record%n_deps), &
            record%dependency_columns(:record%n_deps)
    end subroutine write_scan_unit

    integer(c_long_long) function file_bytes(unit)
        integer, intent(in) :: unit

        inquire (unit=unit, size=file_bytes)
    end function file_bytes

    subroutine read_scan_unit(unit, record, ios)
        integer, intent(in) :: unit
        type(scan_unit_t), intent(out) :: record
        integer, intent(out) :: ios
        integer :: n_modules

        read(unit, iostat=ios) record%filename, record%module_name, &
            record%program_name, record%is_program, record%is_test, &
            record%has_other_units, &
            record%source_line, record%source_column, record%n_deps, n_modules
        if (ios /= 0) return
        if (n_modules < 0 .or. int(n_modules, c_long_long)*MAX_NAME > &
            file_bytes(unit)) then
            ios = 1
            return
        end if
        allocate (record%additional_modules(n_modules))
        if (n_modules > 0) read (unit, iostat=ios) record%additional_modules
        if (ios /= 0) return
        ! A corrupt count cannot allocate more than the file holds. A rejected
        ! cache is rescanned.
        if (record%n_deps < 0 .or. int(record%n_deps, c_long_long)*MAX_NAME > &
            file_bytes(unit)) then
            ios = 1
            return
        end if
        allocate(record%deps(record%n_deps), &
            record%dependency_lines(record%n_deps), &
            record%dependency_columns(record%n_deps))
        if (record%n_deps == 0) return
        read(unit, iostat=ios) record%deps, record%dependency_lines, &
            record%dependency_columns
    end subroutine read_scan_unit

    subroutine cache_file(root, path)
        character(len=*), intent(in) :: root
        character(len=*), intent(out) :: path

        character(len=MAX_PATH) :: cache_root, directory
        character(len=16) :: key
        integer(8) :: hash

        path = ''
        if (len_trim(root) == 0) return
        if (root(1:1) /= '/') return
        call get_environment_variable('FO_CACHE_DIR', cache_root)
        if (len_trim(cache_root) == 0) then
            call get_environment_variable('HOME', cache_root)
            if (len_trim(cache_root) == 0) return
            cache_root = trim(cache_root)//'/.cache/fo'
        end if
        directory = trim(cache_root)//'/scan/v1'
        call fs_make_dir(directory)
        hash = fnv1a_string(trim(root))
        write (key, '(z16.16)') hash
        path = trim(directory)//'/'//key
    end subroutine cache_file

end module fo_scan_cache
