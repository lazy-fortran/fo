module fo_scan_cache
    use fo_scan_types, only: scan_unit_t, MAX_NAME, MAX_PATH
    use fo_fs, only: fs_make_dir, fs_rename, fs_stat_key, fs_touch_if_older, &
        fs_dir_trim_lru
    use fo_cache, only: cache_env_size
    use fo_util, only: make_sibling_tmpfile, delete_tmpfile
    use fortstd_hash, only: fnv1a_string
    use fortstd_map, only: str_map_t
    use, intrinsic :: iso_c_binding, only: c_long_long
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    character(len=16), parameter :: CACHE_MAGIC = 'fo-scan-v10'
    !! FO_SCAN_CACHE_MAX_SIZE bounds scan/v1 (default 1G, 0 = no bound);
    !! saves trim it at most every TRIM_PERIOD seconds, and loads that hit
    !! refresh the file mtime at most every TOUCH_AGE seconds.
    integer, parameter :: TRIM_PERIOD = 300, TOUCH_AGE = 3600

    public :: scan_cache_load, scan_cache_known, scan_cache_load_trusted, scan_cache_save
    public :: scan_recall

    type :: remembered_t
        integer(c_long_long) :: state(5) = 0
        type(scan_unit_t) :: unit
    end type remembered_t

    !! Scans of this process, by path. A run asks for the same files several times.
    type(remembered_t), allocatable, save :: remembered(:)
    type(str_map_t), save :: remembered_at
    integer, save :: n_remembered = 0

contains

    subroutine scan_cache_load(root, paths, units, known, hit)
        !! Units of the paths whose files are as they were at the last scan of
        !! root. hit: all of them, and root had no other files.
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: paths(:)
        type(scan_unit_t), intent(inout) :: units(:)
        logical, intent(out) :: known(:)
        logical, intent(out) :: hit

        character(len=MAX_PATH) :: file, stored_root, stored_path
        character(len=16) :: magic
        integer(c_long_long) :: stored_state(5), state(5)
        type(scan_unit_t) :: unit
        integer :: u, ios, i, k, at, n_stored
        logical :: ok

        hit = .false.
        do i = 1, size(paths)
            call scan_recall(paths(i), units(i), known(i))
        end do
        hit = all(known) .and. size(paths) > 0
        if (hit) return
        known = .false.
        call cache_file(root, file)
        if (len_trim(file) == 0) return
        open (newunit=u, file=trim(file), access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (u, iostat=ios) magic, stored_root, n_stored
        if (ios /= 0 .or. magic /= CACHE_MAGIC .or. &
            trim(stored_root) /= trim(root)) then
            close (u)
            return
        end if
        at = 0
        do i = 1, n_stored
            read (u, iostat=ios) stored_path, stored_state
            if (ios == 0) call read_scan_unit(u, unit, ios)
            if (ios /= 0) exit
            ! Both lists have the same order, so the next path is usually it.
            do k = 1, size(paths)
                at = mod(at, size(paths)) + 1
                if (paths(at) == stored_path) exit
            end do
            if (k > size(paths)) cycle
            call file_state(paths(at), state, ok)
            if (.not. ok) cycle
            if (any(state /= stored_state)) cycle
            units(at) = unit
            known(at) = .true.
            call remember(paths(at), state, unit)
        end do
        close (u)
        hit = ios == 0 .and. n_stored == size(paths) .and. all(known)
        if (.not. any(known)) return
        call fs_touch_if_older(file, TOUCH_AGE)
        call trim_cache(file)
    end subroutine scan_cache_load

    subroutine file_state(path, state, ok)
        !! Differs after every write, even one that restores size and time.
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(out) :: state(5)
        logical, intent(out) :: ok

        ok = fs_stat_key(path, state(1), state(2), state(3), state(4), state(5)) == 0
    end subroutine file_state

    subroutine remember(path, state, unit)
        character(len=*), intent(in) :: path
        integer(c_long_long), intent(in) :: state(5)
        type(scan_unit_t), intent(in) :: unit
        type(remembered_t), allocatable :: more(:)
        integer(int64) :: at
        integer :: i

        !$omp critical (scan_memory)
        if (.not. remembered_at%get(trim(path), at)) then
            if (.not. allocated(remembered)) allocate (remembered(256))
            if (n_remembered == size(remembered)) then
                allocate (more(2*n_remembered))
                do i = 1, n_remembered
                    more(i) = remembered(i)
                end do
                call move_alloc(more, remembered)
            end if
            n_remembered = n_remembered + 1
            at = n_remembered
            call remembered_at%set(trim(path), at)
        end if
        remembered(at) = remembered_t(state, unit)
        !$omp end critical (scan_memory)
    end subroutine remember

    subroutine scan_recall(path, unit, found)
        !! The scan this process already has of the file, if it is unchanged.
        character(len=*), intent(in) :: path
        type(scan_unit_t), intent(inout) :: unit
        logical, intent(out) :: found
        integer(c_long_long) :: state(5)
        integer(int64) :: at
        logical :: ok

        found = .false.
        if (n_remembered == 0) return
        call file_state(path, state, ok)
        if (.not. ok) return
        !$omp critical (scan_memory)
        if (remembered_at%get(trim(path), at)) then
            if (all(remembered(at)%state == state)) then
                unit = remembered(at)%unit
                found = .true.
            end if
        end if
        !$omp end critical (scan_memory)
    end subroutine scan_recall

    subroutine scan_cache_known(root, paths, known)
        !! Which paths scan_cache_load would find.
        character(len=*), intent(in) :: root
        character(len=*), intent(in) :: paths(:)
        logical, allocatable, intent(out) :: known(:)
        type(scan_unit_t), allocatable :: units(:)
        logical :: hit

        allocate (units(size(paths)), known(size(paths)))
        call scan_cache_load(root, paths, units, known, hit)
    end subroutine scan_cache_known

    subroutine scan_cache_load_trusted(root, units, hit)
        !! Load a scan after a caller has independently validated the complete
        !! source tree (the warm build stamp does this). This avoids enumerating
        !! the directory a second time on the warm test path.
        character(len=*), intent(in) :: root
        type(scan_unit_t), allocatable, intent(out) :: units(:)
        logical, intent(out) :: hit

        character(len=MAX_PATH) :: file, stored_root, stored_path
        character(len=16) :: magic
        integer(c_long_long) :: stored_state(5)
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
            read (u, iostat=ios) stored_path, stored_state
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
        integer(c_long_long) :: state(5)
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
            call file_state(paths(i), state, ok)
            if (.not. ok) then
                close (u)
                call delete_tmpfile(tmpfile)
                return
            end if
            stored_path = paths(i)
            if (root(:min(12, len(root))) /= '/content-v1/') &
                call remember(paths(i), state, units(i))
            write (u, iostat=ios) stored_path, state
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
        integer :: n_modules, n_smods

        n_modules = 0
        n_smods = 0
        if (allocated(record%smods)) n_smods = size(record%smods)
        if (allocated(record%additional_modules)) &
            n_modules = size(record%additional_modules)
        write(unit, iostat=ios) record%filename, record%module_name, &
            record%program_name, record%is_program, record%is_test, &
            record%has_other_units, &
            record%has_module_facts, record%defines_module, record%smods_certain, &
            record%stands_alone, record%recovered, &
            record%source_line, record%source_column, record%n_deps, n_modules, n_smods
        if (ios /= 0) return
        if (n_smods > 0) write (unit, iostat=ios) record%smods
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
        integer :: n_modules, n_smods

        read(unit, iostat=ios) record%filename, record%module_name, &
            record%program_name, record%is_program, record%is_test, &
            record%has_other_units, &
            record%has_module_facts, record%defines_module, record%smods_certain, &
            record%stands_alone, record%recovered, &
            record%source_line, record%source_column, record%n_deps, n_modules, n_smods
        if (ios /= 0) return
        if (n_smods < 0 .or. int(n_smods, c_long_long)*MAX_NAME > file_bytes(unit)) then
            ios = 1
            return
        end if
        allocate (record%smods(n_smods))
        if (n_smods > 0) read (unit, iostat=ios) record%smods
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
