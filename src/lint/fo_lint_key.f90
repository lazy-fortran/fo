module fo_lint_key
    !! What the warnings of gfortran for a file depend on: the file, the modules
    !! it uses, the options and the compiler. With the same key they need not be
    !! found again.
    use fo_cache, only: cache_digest, cache_file_digest, hash_mod_file, HASH_LEN
    use fo_scan, only: scan_file_cached, scan_unit_t
    use fortcache_compiler, only: compiler_environment_key
    use fo_fs, only: fs_find_executable
    use fortstd_map, only: str_map_t
    use fortstd_string, only: string_list_t
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private
    public :: warning_keys

    character(len=*), parameter :: SCHEMA = 'fo-lint-warnings-1'

contains

    subroutine warning_keys(files, options, folders, keys)
        !! `folders`: where the compiler looks for modules, in this order.
        !! An empty key: the file includes others or is a submodule, whose
        !! warnings depend on more.
        character(len=*), intent(in) :: files(:), options, folders(:)
        character(len=HASH_LEN), allocatable, intent(out) :: keys(:)
        type(scan_unit_t), allocatable :: units(:)
        character(len=HASH_LEN) :: base(3), content
        character(len=512) :: compiler
        integer, allocatable :: status(:)
        integer :: i
        logical :: is_there

        allocate (keys(size(files)), units(size(files)), status(size(files)))
        keys = ''
        status = 1
        !$omp parallel do schedule(dynamic)
        do i = 1, size(files)
            if (len_trim(files(i)) > 0) call scan_file_cached(trim(files(i)), units(i), status(i))
        end do
        !$omp end parallel do
        call fs_find_executable('gfortran', compiler, is_there)
        content = ''
        if (is_there) call cache_file_digest(trim(compiler), content)
        if (len_trim(content) == 0) return
        base(1) = content
        call text_key(SCHEMA//new_line('a')//options, base(2))
        call text_key(compiler_environment_key(), base(3))
        call add_modules(files, folders, units, status == 0, cache_digest(base, 3), keys)
    end subroutine warning_keys

    subroutine add_modules(files, folders, units, is_known, base, keys)
        character(len=*), intent(in) :: files(:), folders(:), base
        type(scan_unit_t), intent(in) :: units(:)
        logical, intent(in) :: is_known(:)
        character(len=HASH_LEN), intent(inout) :: keys(:)
        type(str_map_t) :: numbers
        type(string_list_t) :: names
        character(len=HASH_LEN), allocatable :: digests(:), parts(:)
        logical :: is_there
        integer :: i, k
        integer(int64) :: place

        do i = 1, size(files)
            if (.not. is_known(i)) cycle
            do k = 1, units(i)%n_deps
                if (numbers%has(trim(units(i)%deps(k)))) cycle
                call names%push(trim(units(i)%deps(k)))
                call numbers%set(trim(units(i)%deps(k)), int(names%n, int64))
            end do
        end do
        allocate (digests(names%n))
        digests = ''
        !$omp parallel do schedule(dynamic) private(k, is_there)
        do i = 1, names%n
            do k = 1, size(folders)
                inquire (file=trim(folders(k))//'/'//names%items(i)%s//'.mod', exist=is_there)
                if (.not. is_there) cycle
                call hash_mod_file(trim(folders(k))//'/'//names%items(i)%s//'.mod', digests(i))
                exit
            end do
        end do
        !$omp end parallel do
        !$omp parallel do schedule(dynamic) private(k, parts, place)
        do i = 1, size(files)
            if (.not. is_known(i)) cycle
            if (.not. units(i)%stands_alone .or. is_submodule(units(i))) cycle
            allocate (parts(3 + 2*units(i)%n_deps))
            parts(1) = base
            call text_key(trim(files(i)), parts(2))
            call cache_file_digest(trim(files(i)), parts(3))
            do k = 1, units(i)%n_deps
                call text_key(trim(units(i)%deps(k)), parts(2 + 2*k))
                if (numbers%get(trim(units(i)%deps(k)), place)) parts(3 + 2*k) = digests(place)
            end do
            if (len_trim(parts(3)) > 0) keys(i) = cache_digest(parts, size(parts))
            deallocate (parts)
        end do
        !$omp end parallel do
    end subroutine add_modules

    pure logical function is_submodule(unit)
        type(scan_unit_t), intent(in) :: unit

        is_submodule = .false.
        if (allocated(unit%smods)) is_submodule = any(index(unit%smods, '@') > 0)
    end function is_submodule

    subroutine text_key(text, key)
        character(len=*), intent(in) :: text
        character(len=HASH_LEN), intent(out) :: key
        character(len=max(1, len(text))) :: part(1)

        part(1) = text
        key = cache_digest(part, 1)
    end subroutine text_key

end module fo_lint_key
