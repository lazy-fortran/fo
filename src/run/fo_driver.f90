module fo_driver
    !! Capture and retain the exact native fo image for one Gremlin session.
    use, intrinsic :: iso_fortran_env, only: int64
    use fortstd_hash, only: sha256_file
    use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, &
        STD_ERR_EXISTS, STD_ERR_IO
    use fortstd_system
    implicit none
    private

    integer, parameter :: DRIVER_DIGEST_LEN = 64
    integer, parameter :: PATH_LEN = 4096

    type, public :: driver_pin_t
        character(len=PATH_LEN) :: path = ''
        character(len=DRIVER_DIGEST_LEN) :: digest = ''
        integer(int64) :: size = 0_int64
    end type driver_pin_t

    public :: driver_remember_image, driver_pin_current, driver_pin_existing

    type(file_t), save :: image
    logical, save :: image_is_open = .false.

contains

    subroutine driver_remember_image()
        !! Opens the file this program runs from. A program calls this first: on
        !! macOS the file cannot be found any more once its name leads to another.
        type(status_t) :: status

        if (image_is_open) return
        call program_open_own(image, status)
        image_is_open = status%ok()
    end subroutine driver_remember_image

    subroutine driver_pin_current(session_state_dir, pin, ierr, message)
        character(len=*), intent(in) :: session_state_dir
        type(driver_pin_t), intent(out) :: pin
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        character(len=:), allocatable :: root, stage
        character(len=DRIVER_DIGEST_LEN) :: digest
        type(folder_t) :: folder
        type(file_info_t) :: info
        type(status_t) :: status, ending
        integer :: hash_status

        pin = driver_pin_t()
        call driver_pin_root(session_state_dir, root, ierr, message)
        if (ierr /= 0) return
        ierr = 1
        call driver_remember_image()
        if (.not. image_is_open) then
            message = 'cannot identify the native running fo image'
            return
        end if
        call folder_create(root, status, permissions=int(o'700'))
        if (status%ok() .or. status%code == STD_ERR_EXISTS) &
            call open_private_root(root, folder, status)
        if (.not. status%ok()) then
            message = 'fo driver pin directory: '//status%message
            return
        end if

        call stage_image(folder, stage, status)
        if (.not. status%ok()) then
            call folder_close(folder, ending)
            message = 'cannot stage the native running fo image: '//status%message
            return
        end if
        call file_info(stage, info, status, folder, follow=.false.)
        call sha256_file(root//'/'//stage, digest, hash_status)
        if (hash_status /= 0) status = status_fail(STD_ERR_IO, 'hash '//stage)
        if (status%ok()) call name_rename(stage, digest, status, folder, folder, &
            replace=.false.)
        if (.not. status%ok()) call file_remove(stage, ending, folder)
        ! an earlier start of the same image has made the same pin
        if (status%code == STD_ERR_EXISTS) status = ending
        if (status%ok()) call folder_sync(root, status)
        call folder_close(folder, ending)
        if (.not. status%ok()) then
            message = 'cannot pin the running fo image: '//status%message
            return
        end if
        call driver_pin_existing(session_state_dir, digest, info%size, pin, ierr, message)
    end subroutine driver_pin_current

    subroutine driver_pin_existing(session_state_dir, digest, expected_size, &
            pin, ierr, message)
        character(len=*), intent(in) :: session_state_dir, digest
        integer(int64), intent(in) :: expected_size
        type(driver_pin_t), intent(out) :: pin
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        character(len=:), allocatable :: root, path
        character(len=DRIVER_DIGEST_LEN) :: actual_digest
        type(folder_t) :: folder
        type(status_t) :: status, closing
        integer :: hash_status

        pin = driver_pin_t()
        call driver_pin_root(session_state_dir, root, ierr, message)
        if (ierr /= 0) return
        ierr = 1
        if (.not. valid_digest(digest) .or. expected_size <= 0_int64) then
            message = 'stored fo driver identity is incomplete'
            return
        end if
        call open_private_root(root, folder, status)
        if (.not. status%ok()) then
            message = 'stored fo driver pin directory is missing or not owned'
            return
        end if
        call folder_close(folder, closing)
        path = root//'/'//trim(digest)
        if (.not. is_pin(path, expected_size)) then
            message = 'stored fo driver pin is missing or has changed permissions'// &
                ' or size'
            return
        end if
        call sha256_file(path, actual_digest, hash_status)
        if (hash_status /= 0) then
            message = 'stored fo driver pin cannot be hashed'
            return
        end if
        if (actual_digest /= digest) then
            message = 'stored fo driver pin failed SHA-256 validation'
            return
        end if
        pin%path = path
        pin%digest = actual_digest
        pin%size = expected_size
        ierr = 0
    end subroutine driver_pin_existing

    subroutine open_private_root(root, folder, status)
        !! Only a folder that nobody else can use holds programs fo starts.
        character(len=*), intent(in) :: root
        type(folder_t), intent(out) :: folder
        type(status_t), intent(out) :: status
        type(status_t) :: closing

        call folder_open(folder, root, status, follow=.false.)
        if (.not. status%ok()) return
        if (file_is_own(root, alone=.true.)) return
        call folder_close(folder, closing)
        status = status_fail(STD_ERR_ARGUMENT, root//' is open to other users')
    end subroutine open_private_root

    subroutine stage_image(folder, stage, status)
        !! A read-only copy of the running image under a new name in `folder`.
        type(folder_t), intent(in) :: folder
        character(len=:), allocatable, intent(out) :: stage
        type(status_t), intent(out) :: status

        character(len=:), allocatable :: buffer
        type(file_t) :: file
        type(status_t) :: ending
        integer(int64) :: at, got

        call random_name(stage, status)
        stage = '.stage-'//stage
        if (.not. status%ok()) return
        call file_open(file, stage, OPEN_WRITE, status, MUST_CREATE, int(o'600'), folder)
        if (.not. status%ok()) return
        allocate (character(len=131072) :: buffer)
        at = 0
        do
            call file_read_at(image, at, buffer, len(buffer, int64), got, status)
            if (.not. status%ok() .or. got == 0) exit
            call file_write_at(file, at, buffer, got, status)
            if (.not. status%ok()) exit
            at = at + got
        end do
        if (status%ok()) call file_set_permissions(stage, int(o'555'), status, folder)
        if (status%ok()) call file_sync(file, status)
        call file_close(file, ending)
        if (status%ok()) status = ending
        if (.not. status%ok()) call file_remove(stage, ending, folder)
    end subroutine stage_image

    logical function is_pin(path, size)
        !! Whether this is the user's own program of that size that nobody can write.
        character(len=*), intent(in) :: path
        integer(int64), intent(in) :: size
        type(file_info_t) :: info
        type(status_t) :: status

        call file_info(path, info, status, follow=.false.)
        is_pin = status%ok() .and. info%kind == KIND_FILE .and. info%size == size .and. &
            iand(info%permissions, int(o'222')) == 0
        if (is_pin) is_pin = file_is_own(path)
        if (is_pin) is_pin = file_is_program(path)
    end function is_pin

    subroutine driver_pin_root(session_state_dir, root, ierr, message)
        character(len=*), intent(in) :: session_state_dir
        character(len=:), allocatable, intent(out) :: root
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        root = trim(session_state_dir)//'/driver-pins'
        ierr = 0
        message = ''
        if (len_trim(session_state_dir) > 0 .and. index(root, achar(0)) == 0 .and. &
            len(root) + 1 + DRIVER_DIGEST_LEN <= PATH_LEN) return
        ierr = 1
        message = 'Gremlin session path cannot hold its fo driver pin directory'
    end subroutine driver_pin_root

    pure logical function valid_digest(digest)
        character(len=*), intent(in) :: digest

        valid_digest = len_trim(digest) == DRIVER_DIGEST_LEN .and. &
            verify(trim(digest), '0123456789abcdef') == 0
    end function valid_digest

end module fo_driver
