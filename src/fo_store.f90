module fo_store
    !! Results by the key of what made them. `results/KEY` names files in
    !! `files/HASH`, which are never changed. A build has them as further
    !! names of the same files, so nothing is copied.
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
    use fo_fetch, only: cache_folder
    use fo_text, only: environment, LINE, natural, stop_with
    use fortstd_hash, only: sha256_file
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, split
    use fortstd_system, only: file_copy, file_info, file_info_t, file_read_all, file_remove, file_set_modified, &
        file_set_permissions, file_write_all, folder_create, folder_exists, folder_list, name_rename, random_name, time_now
    implicit none
    private

    type, public :: product_t
        character(len=:), allocatable :: path, hash
    end type product_t

    type :: entry_t
        character(len=:), allocatable :: path
        integer(int64) :: used = 0, size = 0
    end type entry_t

    integer(int64), parameter :: HOUR = 3600000000000_int64
    character(len=:), allocatable, save :: root

    interface
        integer(c_int) function c_link(from, to) bind(C, name='link')
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: from(*), to(*)
        end function c_link
    end interface

    public :: store_find, store_keep, store_note, store_trim, store_open, store_drop

contains

    subroutine store_open()
        type(status_t) :: status
        character(len=*), parameter :: DIGITS = '0123456789abcdef'
        integer :: i, j
        if (allocated(root)) return
        root = cache_folder() // '/store3'
        if (folder_exists(root // '/results/ff')) return
        do i = 1, 16
            do j = 1, 16
                call folder_create(root // '/files/' // DIGITS(i:i) // DIGITS(j:j), status, parents=.true.)
                call folder_create(root // '/results/' // DIGITS(i:i) // DIGITS(j:j), status, parents=.true.)
            end do
        end do
    end subroutine store_open

    subroutine store_find(key, products, note, found)
        !! Puts the files of a result in their places. `note` is the text that
        !! was kept with it.
        character(len=*), intent(in) :: key
        type(product_t), allocatable, intent(out) :: products(:)
        character(len=:), allocatable, intent(out) :: note
        logical, intent(out) :: found
        character(len=:), allocatable :: text
        type(string_list_t) :: lines, parts
        type(status_t) :: status
        type(file_info_t) :: info
        integer :: k, n
        found = .false.
        note = ''
        allocate (products(0))
        call file_read_all(place('results', key), text, status)
        if (.not. status%ok()) return
        ! number of files, a line for each, then the note
        lines = split(text, LINE)
        n = int(natural(lines%items(1)%s))
        if (n < 0 .or. lines%n < n + 2) return
        deallocate (products)
        allocate (products(n))
        do k = 1, n
            parts = split(lines%items(k + 1)%s, achar(9))
            if (parts%n /= 3) return
            products(k)%path = parts%items(1)%s
            products(k)%hash = parts%items(2)%s
            call file_info(place('files', products(k)%hash), info, status)
            if (.not. status%ok()) return
            if (info%size /= natural(parts%items(3)%s)) return
            call put(place('files', products(k)%hash), products(k)%path, status)
            if (.not. status%ok()) return
            call touch(place('files', products(k)%hash), info)
        end do
        k = 1
        do n = 1, size(products) + 1
            k = k + index(text(k:), LINE)
        end do
        note = text(k:)
        call file_info(place('results', key), info, status)
        call touch(place('results', key), info)
        found = .true.
    end subroutine store_find

    subroutine store_keep(key, made, products, note)
        !! Takes the files `made` and leaves them at the paths of `products`.
        character(len=*), intent(in) :: key, note
        type(string_list_t), intent(in) :: made
        type(product_t), intent(inout) :: products(:)
        character(len=:), allocatable :: text
        character(len=20) :: number
        type(status_t) :: status
        type(file_info_t) :: info
        integer :: k
        logical :: is_kept, one_is_kept
        write (number, '(i0)') size(products)
        text = trim(number) // LINE
        is_kept = .true.
        do k = 1, size(products)
            call keep_file(made%items(k)%s, products(k)%hash, info, one_is_kept)
            is_kept = is_kept .and. one_is_kept
            call name_rename(made%items(k)%s, products(k)%path, status)
            if (.not. status%ok()) call stop_with(products(k)%path // ': ' // status%message)
            write (number, '(i0)') info%size
            text = text // products(k)%path // achar(9) // products(k)%hash // achar(9) // trim(number) // LINE
        end do
        ! without a place in the store the build goes on, it only has to do it again
        if (is_kept) call file_write_all(place('results', key), text // note, status)
    end subroutine store_keep

    subroutine store_note(key, note)
        !! A result without files.
        character(len=*), intent(in) :: key, note
        type(product_t) :: none(0)
        call store_keep(key, string_list_t(), none, note)
    end subroutine store_note

    subroutine keep_file(path, hash, info, is_kept)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: hash
        type(file_info_t), intent(out) :: info
        logical, intent(out) :: is_kept
        character(len=64) :: hex
        type(status_t) :: status
        integer :: ierr
        call sha256_file(path, hex, ierr)
        call file_info(path, info, status)
        if (ierr /= 0 .or. .not. status%ok()) call stop_with('cannot read ' // path)
        hash = hex
        ! nobody may change what other folders share
        call file_set_permissions(path, merge(int(o'555'), int(o'444'), iand(info%permissions, int(o'111')) /= 0), status)
        call put(path, place('files', hash), status)
        is_kept = status%ok()
    end subroutine keep_file

    subroutine put(from, to, status)
        !! Another name for the same file, or a copy on another disk.
        character(len=*), intent(in) :: from, to
        type(status_t), intent(out) :: status
        character(len=:), allocatable :: suffix
        if (c_link(from // c_null_char, to // c_null_char) == 0) return
        call random_name(suffix, status)
        if (c_link(from // c_null_char, to // '.' // suffix // c_null_char) == 0) then
            call name_rename(to // '.' // suffix, to, status)
            ! renaming to another name of the same file leaves both
            if (status%ok()) call discard(to // '.' // suffix)
        else
            call file_copy(from, to // '.' // suffix, status, share=.true.)
            if (status%ok()) call name_rename(to // '.' // suffix, to, status)
            if (.not. status%ok()) call discard(to // '.' // suffix)
        end if
    end subroutine put

    subroutine discard(path)
        character(len=*), intent(in) :: path
        type(status_t) :: status
        call file_remove(path, status)
    end subroutine discard

    subroutine touch(path, info)
        !! The time says when the entry was used last, to the hour.
        character(len=*), intent(in) :: path
        type(file_info_t), intent(in) :: info
        type(status_t) :: status
        if (time_now() - info%modified > 24*HOUR) call file_set_modified(path, time_now(), status)
    end subroutine touch

    function place(kind, name) result(path)
        character(len=*), intent(in) :: kind, name
        character(len=:), allocatable :: path
        path = root // '/' // kind // '/' // name(1:2) // '/' // name
    end function place

    subroutine store_trim()
        !! Once a day the entries unused for the longest time go, until the rest
        !! fits FO_CACHE_SIZE GiB, 5 without it.
        type(status_t) :: status
        type(file_info_t) :: info
        integer(int64) :: limit
        call store_open()
        call file_info(root // '/trimmed', info, status)
        if (status%ok() .and. time_now() - info%modified < 24*HOUR) return
        call file_write_all(root // '/trimmed', '', status)
        limit = natural(environment('FO_CACHE_SIZE'))
        if (limit < 0) limit = 5
        call store_drop(limit*1024_int64**3)
    end subroutine store_trim

    subroutine store_drop(limit)
        integer(int64), intent(in) :: limit
        type(entry_t), allocatable :: entries(:)
        integer(int64), allocatable :: times(:)
        integer(int64) :: total, oldest, newest, middle, sum_
        integer :: k, step
        call store_open()
        call collect(entries)
        total = sum(entries%size)
        if (total <= limit) return
        times = entries%used
        oldest = minval(times)
        newest = maxval(times) + 1
        do step = 1, 62                         ! the time that leaves 80 % of the limit
            middle = oldest + (newest - oldest)/2
            if (middle == oldest) exit
            sum_ = sum(entries%size, mask=times >= middle)
            if (sum_ > limit/5*4) then
                oldest = middle
            else
                newest = middle
            end if
        end do
        do k = 1, size(entries)
            if (times(k) < newest) call discard(entries(k)%path)
        end do
    end subroutine store_drop

    subroutine collect(entries)
        type(entry_t), allocatable, intent(out) :: entries(:)
        type(entry_t), allocatable :: grown(:)
        type(string_list_t) :: folders, names
        integer, allocatable :: kinds(:), inner(:)
        type(status_t) :: status
        type(file_info_t) :: info
        character(len=:), allocatable :: folder
        integer :: kind, i, k, n
        allocate (entries(4096))
        n = 0
        do kind = 1, 2
            folder = root // '/' // trim(merge('files  ', 'results', kind == 1))
            call folder_list(folder, folders, kinds, status)
            do i = 1, folders%n
                call folder_list(folder // '/' // folders%items(i)%s, names, inner, status)
                do k = 1, names%n
                    if (n == size(entries)) then
                        allocate (grown(2*n))
                        grown(:n) = entries
                        call move_alloc(grown, entries)
                    end if
                    n = n + 1
                    entries(n)%path = folder // '/' // folders%items(i)%s // '/' // names%items(k)%s
                    call file_info(entries(n)%path, info, status)
                    entries(n)%used = info%modified
                    entries(n)%size = max(info%occupied, 4096_int64)
                end do
            end do
        end do
        entries = entries(:n)
    end subroutine collect

end module fo_store
