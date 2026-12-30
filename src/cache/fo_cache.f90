module fo_cache
    !! fo's binding over the shared fortsched action cache: it owns fo's cache
    !! namespace (FO_CACHE_DIR override, $HOME/.cache/fo default) and re-exports
    !! the action/keying API that lives in fortsched_action_cache.
    use fortsched_action_cache, only: cache_t, HASH_LEN, &
        action_cache_root, action_cache_store_root, action_cache_schema, &
        action_cache_init, cache_key_for, cache_lookup, cache_restore_action, &
        cache_store_action, cache_action_mod_key, cache_store_binary, &
        cache_restore_binary, cache_binary_matches, cache_digest, &
        cache_file_digest, hash_mod_file
    use fortsched_action_result_store, only: action_result_store_policy
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    character(len=*), parameter :: FO_CACHE_ENV = 'FO_CACHE_DIR'
    character(len=*), parameter :: FO_CACHE_SUBDIR = 'fo'
    logical, save :: policy_set = .false.

    public :: cache_t, HASH_LEN
    public :: cache_init, cache_root, cache_store_root, cache_schema
    public :: cache_key_for, cache_lookup, cache_restore_action, &
        cache_store_action, cache_action_mod_key
    public :: cache_store_binary, cache_restore_binary, cache_binary_matches
    public :: cache_digest, cache_file_digest, hash_mod_file
    public :: cache_env_size

contains

    subroutine cache_root(root)
        !! FO_CACHE_DIR overrides the location; the parallel test runner sets it
        !! per test process so concurrent builds never share one cache. The
        !! default is $HOME/.cache/fo.
        character(len=*), intent(out) :: root

        call action_cache_root(FO_CACHE_ENV, FO_CACHE_SUBDIR, root)
    end subroutine cache_root

    subroutine cache_store_root(root)
        character(len=*), intent(out) :: root

        call action_cache_store_root(FO_CACHE_ENV, FO_CACHE_SUBDIR, root)
    end subroutine cache_store_root

    subroutine cache_schema(schema)
        character(len=*), intent(out) :: schema

        call action_cache_schema(schema)
    end subroutine cache_schema

    subroutine cache_init(c, ierr, compile)
        !! FO_CACHE_MAX_SIZE caps the shared store (default 10G; K/M/G/T
        !! suffixes, 0 disables). FO_CACHE_GRACE (seconds, default 3600)
        !! protects entries used or published that recently from eviction.
        !! FO_CACHE_MAX_AGE (seconds, default 30 days, 0 disables) evicts
        !! entries unused that long even below the size cap. FO_CACHE_SYNC=1
        !! makes every store write durable (fsync); by default it is not.
        type(cache_t), intent(out) :: c
        integer, intent(out) :: ierr
        logical, intent(in), optional :: compile
        integer(int64) :: max_bytes, grace, max_age
        logical :: ok, compile_store
        character(len=512) :: override
        character(len=8) :: sync

        compile_store = .false.
        if (present(compile)) compile_store = compile
        override = ''
        if (compile_store) call get_environment_variable( &
            'FO_COMPILE_CACHE_DIR', override)
        if (len_trim(override) > 0) then
            call action_cache_init(c, 'FO_COMPILE_CACHE_DIR', FO_CACHE_SUBDIR, ierr)
        else
            call action_cache_init(c, FO_CACHE_ENV, FO_CACHE_SUBDIR, ierr)
        end if
        !$omp critical (fo_cache_policy)
        if (.not. policy_set) then
            max_bytes = 10_int64 * 1024_int64**3
            grace = 3600_int64
            max_age = 30_int64 * 86400_int64
            call cache_env_size('FO_CACHE_MAX_SIZE', max_bytes, ok)
            call cache_env_size('FO_CACHE_GRACE', grace, ok)
            call cache_env_size('FO_CACHE_MAX_AGE', max_age, ok)
            ! Like ccache, no fsync per entry: every entry can be recomputed,
            ! the store rejects and replaces damaged objects, and per-object
            ! barriers cost thousands of flushes per cold build.
            call get_environment_variable('FO_CACHE_SYNC', sync)
            call action_result_store_policy(max_bytes=max_bytes, &
                grace_seconds=grace, max_age_seconds=max_age, &
                durable=len_trim(sync) > 0 .and. trim(sync) /= '0')
            policy_set = .true.
        end if
        !$omp end critical (fo_cache_policy)
    end subroutine cache_init

    subroutine cache_env_size(name, value, ok)
        !! Read a non-negative integer with an optional K/M/G/T (1024-based)
        !! suffix; an unset or malformed variable keeps the default.
        character(len=*), intent(in) :: name
        integer(int64), intent(inout) :: value
        logical, intent(out) :: ok
        character(len=64) :: text
        integer(int64) :: number, scale
        integer :: n, ios

        ok = .false.
        call get_environment_variable(name, text)
        text = adjustl(text)
        n = len_trim(text)
        if (n == 0) return
        scale = 1_int64
        select case (text(n:n))
        case ('K', 'k')
            scale = 1024_int64
        case ('M', 'm')
            scale = 1024_int64**2
        case ('G', 'g')
            scale = 1024_int64**3
        case ('T', 't')
            scale = 1024_int64**4
        end select
        if (scale > 1_int64) n = n - 1
        if (n == 0) return
        if (verify(text(1:n), '0123456789') /= 0) return
        read (text(1:n), *, iostat=ios) number
        if (ios /= 0 .or. number < 0_int64) return
        if (number > huge(number) / scale) return
        value = number * scale
        ok = .true.
    end subroutine cache_env_size

end module fo_cache
