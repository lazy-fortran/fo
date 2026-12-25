module fo_reserve
    !! Growth of the tables that hold project data. Their length follows the
    !! project, so no table of names, paths or flags has a fixed capacity.
    implicit none
    private
    public :: reserve, grown_size

    interface reserve
        !! Give list room for needed entries and keep the present ones.
        module procedure reserve_names, reserve_integers, reserve_logicals
    end interface reserve

contains

    pure integer function grown_size(current, needed) result(capacity)
        integer, intent(in) :: current, needed

        capacity = max(8, 2*current, needed)
    end function grown_size

    subroutine reserve_names(list, needed)
        character(len=*), allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        character(len=len(list)), allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(list)) n = size(list)
        if (allocated(list) .and. n >= needed) return
        allocate (grown(grown_size(n, needed)))
        if (n > 0) grown(1:n) = list
        grown(n + 1:) = ''
        call move_alloc(grown, list)
    end subroutine reserve_names

    subroutine reserve_integers(list, needed)
        integer, allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        integer, allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(list)) n = size(list)
        if (allocated(list) .and. n >= needed) return
        allocate (grown(grown_size(n, needed)))
        if (n > 0) grown(1:n) = list
        grown(n + 1:) = 0
        call move_alloc(grown, list)
    end subroutine reserve_integers

    subroutine reserve_logicals(list, needed)
        logical, allocatable, intent(inout) :: list(:)
        integer, intent(in) :: needed
        logical, allocatable :: grown(:)
        integer :: n

        n = 0
        if (allocated(list)) n = size(list)
        if (allocated(list) .and. n >= needed) return
        allocate (grown(grown_size(n, needed)))
        if (n > 0) grown(1:n) = list
        grown(n + 1:) = .false.
        call move_alloc(grown, list)
    end subroutine reserve_logicals

end module fo_reserve
