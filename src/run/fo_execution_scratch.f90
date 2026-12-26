module fo_execution_scratch
    !! A folder for temporary files that belongs to one execution view. The view
    !! and the folder each hold the same reference, which names both, so a
    !! damaged or foreign reference never leads to a deletion. The view may be
    !! renamed.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_gremlin_paths, only: state_code, STATE_OK, STATE_DENIED, STATE_NONE, &
        STATE_FAILED, STATE_CONFLICT, STATE_INVALID
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: file_t, file_info_t, file_open, file_close, file_info, &
        file_is_own, file_read_at, file_write_at, file_sync, file_remove, folder_create, &
        folder_list, folder_remove, folder_remove_tree, name_rename, name_resolve, &
        random_name, OPEN_READ, OPEN_WRITE, MUST_CREATE, KIND_FILE, KIND_FOLDER
    implicit none
    private
    public :: scratch_create, scratch_state, scratch_release, scratch_preserve

    character(len=*), parameter :: IN_VIEW = '/.fo-tmp-ref'
    character(len=*), parameter :: IN_SCRATCH = '/.fo-view-owner'
    character(len=*), parameter :: PREFIX = 'fo-execution-tmp-'
    integer, parameter :: SUFFIX_LEN = 6, PATH_LEN = 4096, REFERENCE_LEN = 40 + PATH_LEN
    integer(int64), parameter :: MARK = int(z'464F544D50524546', int64)

    type :: reference_t
        !! Written as these numbers in the byte order of the computer, then the
        !! path, filled with NUL.
        integer(int64) :: mark = 0
        integer(int64) :: view_device = 0, view_id = 0
        integer(int64) :: scratch_device = 0, scratch_id = 0
        character(len=:), allocatable :: path
    end type reference_t

contains

    subroutine scratch_create(view, parent, path, code)
        !! Creates the folder for `view` below `parent`.
        character(len=*), intent(in) :: view, parent
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: code
        type(file_info_t) :: view_info, scratch_info
        type(reference_t) :: reference
        type(status_t) :: status
        character(len=:), allocatable :: root

        path = ''
        call own_folder(view, view_info, code)
        if (code /= STATE_OK) return
        call name_resolve(parent, root, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        call new_folder(root//'/'//PREFIX, path, code)
        if (code /= STATE_OK) return
        if (len(path) >= PATH_LEN) code = STATE_INVALID
        if (code == STATE_OK) call own_folder(path, scratch_info, code)
        if (code == STATE_OK) then
            reference = reference_t(MARK, view_info%device, view_info%id, &
                scratch_info%device, scratch_info%id, path)
            call write_reference(path//IN_SCRATCH, reference, code)
        end if
        if (code == STATE_OK) call write_reference(view//IN_VIEW, reference, code)
        if (code == STATE_OK) return
        call folder_remove_tree(path, status)
        if (.not. status%ok()) code = state_code(status)
        path = ''
    end subroutine scratch_create

    subroutine scratch_state(view, path, code)
        !! The folder of `view`, blank if it has none. A reference that does not
        !! fit both is an error.
        character(len=*), intent(in) :: view
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: code
        type(reference_t) :: reference, marker
        type(file_info_t) :: info
        type(status_t) :: status
        character(len=:), allocatable :: resolved

        path = ''
        call own_folder(view, info, code)
        if (code /= STATE_OK) return
        call read_reference(view//IN_VIEW, reference, code)
        if (code == STATE_NONE) code = STATE_OK
        if (code /= STATE_OK .or. .not. allocated(reference%path)) return
        code = STATE_DENIED
        if (reference%view_device /= info%device .or. reference%view_id /= info%id .or. &
            .not. is_scratch_name(reference%path)) return
        call own_folder(reference%path, info, code)
        if (code == STATE_NONE) then
            code = STATE_OK
            return
        end if
        if (code /= STATE_OK) return
        call name_resolve(reference%path, resolved, status)
        code = state_code(status)
        if (code == STATE_OK) call read_reference(reference%path//IN_SCRATCH, marker, code)
        if (code /= STATE_OK) return
        code = STATE_DENIED
        if (info%device /= reference%scratch_device .or. &
            info%id /= reference%scratch_id .or. resolved /= reference%path) return
        if (.not. same_reference(reference, marker)) return
        path = reference%path
        code = STATE_OK
    end subroutine scratch_state

    subroutine scratch_release(view, code)
        !! Removes the folder and then the reference to it.
        character(len=*), intent(in) :: view
        integer, intent(out) :: code
        type(status_t) :: status
        character(len=:), allocatable :: path

        call scratch_state(view, path, code)
        if (code /= STATE_OK) return
        if (len(path) > 0) then
            call folder_remove_tree(path, status)
            code = state_code(status)
            if (code /= STATE_OK) return
        end if
        call file_remove(view//IN_VIEW, status)
        code = state_code(status)
        if (code == STATE_NONE) code = STATE_OK
    end subroutine scratch_release

    subroutine scratch_preserve(folder, path, bytes, code)
        !! Moves a folder that shall be kept out of every scratch folder around
        !! it and tells its new path and size. Only a matching marker, not the
        !! name alone, makes a folder a scratch folder.
        character(len=*), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: path
        integer(int64), intent(out) :: bytes
        integer, intent(out) :: code
        type(file_info_t) :: before, above, now
        type(reference_t) :: marker
        type(status_t) :: status
        character(len=:), allocatable :: whole, outside, evidence
        integer :: last

        path = ''
        bytes = 0
        call own_folder(folder, before, code)
        if (code /= STATE_OK) return
        call name_resolve(folder, whole, status)
        code = state_code(status)
        if (code /= STATE_OK) return
        outside = ''
        last = len(whole)
        do
            last = index(whole(:last), '/', back=.true.) - 1
            if (last < 1) exit
            call read_reference(whole(:last)//IN_SCRATCH, marker, code)
            if (code == STATE_NONE) cycle
            if (code == STATE_OK) call own_folder(whole(:last), above, code)
            if (code /= STATE_OK) return
            if (.not. is_scratch_name(whole(:last)) .or. marker%path /= whole(:last) .or. &
                marker%scratch_device /= above%device .or. &
                marker%scratch_id /= above%id) then
                code = STATE_DENIED
                return
            end if
            outside = whole(:max(1, index(whole(:last), '/', back=.true.) - 1))
        end do
        call add_bytes(whole, bytes, 0, code)
        if (code /= STATE_OK) return
        if (len(outside) == 0) then
            path = whole
            return
        end if
        call new_folder(outside//'/fo-failed-evidence-', evidence, code)
        if (code /= STATE_OK) return
        call own_folder(whole, now, code)
        if (code == STATE_OK .and. (now%device /= before%device .or. &
            now%id /= before%id)) code = STATE_DENIED
        if (code == STATE_OK) then
            call name_rename(whole, evidence//'/fixture', status)
            code = state_code(status)
        end if
        if (code == STATE_OK) then
            path = evidence//'/fixture'
        else
            call folder_remove(evidence, status)
        end if
    end subroutine scratch_preserve

    recursive subroutine add_bytes(path, bytes, depth, code)
        character(len=*), intent(in) :: path
        integer(int64), intent(inout) :: bytes
        integer, intent(in) :: depth
        integer, intent(out) :: code
        type(file_info_t) :: info
        type(status_t) :: status
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        integer :: i

        code = STATE_FAILED
        if (depth > 64) return
        call file_info(path, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (info%kind /= KIND_FOLDER) then
            bytes = bytes + info%size
            return
        end if
        call folder_list(path, names, kinds, status)
        code = state_code(status)
        do i = 1, names%n
            if (code /= STATE_OK) return
            call add_bytes(path//'/'//names%items(i)%s, bytes, depth + 1, code)
        end do
    end subroutine add_bytes

    subroutine new_folder(start, path, code)
        !! Creates a folder with a name of its own that begins with `start`.
        character(len=*), intent(in) :: start
        character(len=:), allocatable, intent(out) :: path
        integer, intent(out) :: code
        type(status_t) :: status
        character(len=:), allocatable :: suffix
        integer :: attempt

        path = ''
        do attempt = 1, 100
            call random_name(suffix, status)
            if (.not. status%ok()) exit
            path = start//suffix(:SUFFIX_LEN)
            call folder_create(path, status, permissions=int(o'700'))
            if (state_code(status) /= STATE_CONFLICT) exit
        end do
        code = state_code(status)
    end subroutine new_folder

    subroutine own_folder(path, info, code)
        character(len=*), intent(in) :: path
        type(file_info_t), intent(out) :: info
        integer, intent(out) :: code
        type(status_t) :: status

        call file_info(path, info, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        if (info%kind /= KIND_FOLDER .or. .not. file_is_own(path)) code = STATE_DENIED
    end subroutine own_folder

    pure logical function is_scratch_name(path)
        character(len=*), intent(in) :: path
        integer :: first
        first = index(path, '/', back=.true.) + 1
        is_scratch_name = first > 1 .and. &
            len(path) - first + 1 == len(PREFIX) + SUFFIX_LEN .and. &
            index(path(first:), PREFIX) == 1
    end function is_scratch_name

    pure logical function same_reference(a, b)
        type(reference_t), intent(in) :: a, b
        same_reference = a%view_device == b%view_device .and. a%view_id == b%view_id &
            .and. a%scratch_device == b%scratch_device .and. &
            a%scratch_id == b%scratch_id .and. a%path == b%path
    end function same_reference

    subroutine write_reference(path, reference, code)
        character(len=*), intent(in) :: path
        type(reference_t), intent(in) :: reference
        integer, intent(out) :: code
        type(file_t) :: file
        type(status_t) :: status, other
        character(len=REFERENCE_LEN) :: text

        text = transfer([reference%mark, reference%view_device, reference%view_id, &
            reference%scratch_device, reference%scratch_id], text(:40))// &
            reference%path//repeat(achar(0), PATH_LEN - len(reference%path))
        call file_open(file, path, OPEN_WRITE, status, MUST_CREATE, int(o'600'))
        code = state_code(status)
        if (code /= STATE_OK) return
        call file_write_at(file, 0_int64, text, len(text, int64), status)
        if (status%ok()) call file_sync(file, status)
        call file_close(file, other)
        if (status%ok()) status = other
        code = state_code(status)
        if (code /= STATE_OK) call file_remove(path, other)
    end subroutine write_reference

    subroutine read_reference(path, reference, code)
        character(len=*), intent(in) :: path
        type(reference_t), intent(out) :: reference
        integer, intent(out) :: code
        type(file_t) :: file
        type(file_info_t) :: info
        type(status_t) :: status, closing
        character(len=REFERENCE_LEN) :: text
        integer(int64) :: got, numbers(5)
        integer :: last

        call file_open(file, path, OPEN_READ, status, follow=.false.)
        code = state_code(status)
        if (code /= STATE_OK) return
        call file_info(file, info, status)
        if (status%ok()) call file_read_at(file, 0_int64, text, len(text, int64), got, status)
        code = state_code(status)
        if (code == STATE_OK) then
            if (info%kind /= KIND_FILE .or. info%size /= REFERENCE_LEN .or. &
                got /= REFERENCE_LEN .or. .not. file_is_own(file, alone=.true.)) &
                code = STATE_DENIED
        end if
        call file_close(file, closing)
        if (code /= STATE_OK) return
        numbers = transfer(text(:40), numbers)
        last = index(text(41:), achar(0)) - 1
        if (numbers(1) /= MARK .or. last < 1) then
            code = STATE_DENIED
            return
        end if
        reference = reference_t(numbers(1), numbers(2), numbers(3), numbers(4), &
            numbers(5), text(41:40 + last))
    end subroutine read_reference

end module fo_execution_scratch
