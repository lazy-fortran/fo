module fo_test_random
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: select_random_tests, random_order

contains

    subroutine select_random_tests( &
            names, n_names, requested, seed, selected, n_selected)
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: n_names, requested, seed
        character(len=*), intent(out) :: selected(:)
        integer, intent(out) :: n_selected

        integer :: order(max(0, n_names))

        n_selected = 0
        if (n_names < 1 .or. requested < 1) return
        if (n_names > size(names) .or. &
            size(selected) < min(n_names, requested)) return
        order = random_order(n_names, seed)
        n_selected = min(n_names, requested)
        selected(:n_selected) = names(order(:n_selected))
    end subroutine select_random_tests

    pure function random_order(n, seed) result(order)
        !! 1 to n, mixed.
        integer, intent(in) :: n, seed
        integer :: order(n), i, j, kept
        integer(int64) :: state

        order = [(i, i = 1, n)]
        state = modulo(int(seed, int64), 2147483646_int64) + 1_int64
        do i = n, 2, -1
            call park_miller_step(state)
            j = 1 + int(modulo(state, int(i, int64)))
            kept = order(i)
            order(i) = order(j)
            order(j) = kept
        end do
    end function random_order

    pure subroutine park_miller_step(state)
        integer(int64), intent(inout) :: state

        integer(int64) :: quotient

        quotient = state/127773_int64
        state = 16807_int64*(state - quotient*127773_int64) - &
            2836_int64*quotient
        if (state <= 0_int64) state = state + 2147483647_int64
    end subroutine park_miller_step

end module fo_test_random
