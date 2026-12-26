program test_driver_pin
    !! The pinned copy of the running program: made once, equal to the program,
    !! and refused as soon as anyone could have changed it.
    use fo_driver, only: driver_pin_t, driver_pin_current, driver_pin_existing, &
        driver_remember_image
    use fo_test_harness, only: assert_true, assert_equal_string, assert_equal_integer, &
        finish_assertions, make_scratch
    use fortstd_string, only: string_list_t
    use fortstd_hash, only: sha256_file
    use fortstd_status, only: status_t
    use fortstd_system, only: file_copy, file_info, file_info_t, file_remove, &
        file_set_permissions, folder_create, folder_list, link_create, name_rename, &
        program_own
    implicit none

    character(len=:), allocatable :: state, root, own
    type(driver_pin_t) :: pin, again
    type(status_t) :: status
    character(len=512) :: message
    integer :: ierr

    call driver_remember_image()
    call make_scratch('fo-driver-pin', state)
    root = state//'/driver-pins'
    call program_own(own, status)
    call check_new_pin()
    call check_second_pin()
    call check_identity()
    call check_changed_pin()
    call check_folder()
    call finish_assertions()

contains

    subroutine check_new_pin()
        character(len=64) :: digest
        type(file_info_t) :: info

        call driver_pin_current(state, pin, ierr, message)
        call assert_equal_integer(ierr, 0, 'the running program is pinned: '//trim(message))
        call sha256_file(own, digest, ierr)
        call assert_equal_string(trim(pin%path), root//'/'//digest, &
            'the pin is named after the digest of the program')
        call assert_equal_string(pin%digest, digest, 'the pin has the digest of the program')
        call sha256_file(trim(pin%path), digest, ierr)
        call assert_equal_string(digest, pin%digest, 'the pinned file has the same content')
        call file_info(trim(pin%path), info, status)
        call assert_equal_integer(info%permissions, int(o'555'), &
            'everyone can start the pin and nobody write it')
        call assert_true(info%size == pin%size, 'the pin records its size')
        call file_info(root, info, status)
        call assert_equal_integer(info%permissions, int(o'700'), 'the folder is private')
        call check_one_file('the first pin')
    end subroutine check_new_pin

    subroutine check_second_pin()
        type(file_info_t) :: before, after

        call file_info(trim(pin%path), before, status)
        call driver_pin_current(state, again, ierr, message)
        call assert_equal_integer(ierr, 0, 'a second session pins the same program')
        call assert_equal_string(trim(again%path), trim(pin%path), 'both use the same pin')
        call file_info(trim(pin%path), after, status)
        call assert_true(before%id == after%id, 'the pin that is there is not replaced')
        call check_one_file('the second pin')
        call expect(.true., 'the pin is accepted later')
    end subroutine check_second_pin

    subroutine check_identity()
        call driver_pin_existing(state, pin%digest, pin%size + 1, again, ierr, message)
        call assert_true(ierr /= 0, 'another size is refused')
        call driver_pin_existing(state, pin%digest(1:63), pin%size, again, ierr, message)
        call assert_true(ierr /= 0, 'a short digest is refused')
        call driver_pin_existing(state, repeat('0', 64), pin%size, again, ierr, message)
        call assert_true(ierr /= 0, 'an unknown digest is refused')
        call driver_pin_existing(state, '../'//pin%digest(1:61), pin%size, again, ierr, &
            message)
        call assert_true(index(message, 'identity is incomplete') > 0, &
            'a digest cannot lead out of the folder')
    end subroutine check_identity

    subroutine check_changed_pin()
        character(len=:), allocatable :: path, kept
        integer :: unit
        character(len=1) :: byte

        path = trim(pin%path)
        kept = state//'/kept'
        call file_set_permissions(path, int(o'755'), status)
        call expect(.false., 'a pin that can be written is refused')
        call file_set_permissions(path, int(o'444'), status)
        call expect(.false., 'a pin that cannot be started is refused')

        call name_rename(path, kept, status)
        call link_create(kept, path, status)
        call file_set_permissions(kept, int(o'555'), status)
        call expect(.false., 'a symbolic link to the same program is refused')
        call file_remove(path, status)

        call file_copy(kept, path, status, permissions=int(o'755'))
        open (newunit=unit, file=path, access='stream', form='unformatted', &
            action='readwrite', status='old')
        read (unit, pos=pin%size) byte
        write (unit, pos=pin%size) achar(ieor(iachar(byte), 1))
        close (unit)
        call file_set_permissions(path, int(o'555'), status)
        call expect(.false., 'one changed byte is refused')
        call assert_true(index(message, 'SHA-256') > 0, 'the digest shows the changed byte')
        call driver_pin_current(state, again, ierr, message)
        call assert_true(ierr /= 0, 'a new session does not accept the changed pin either')

        call file_remove(path, status)
        call name_rename(kept, path, status)
        call expect(.true., 'the original pin is accepted again')
    end subroutine check_changed_pin

    subroutine check_folder()
        character(len=:), allocatable :: other

        call file_set_permissions(root, int(o'750'), status)
        call expect(.false., 'a folder that others can use is refused')
        call driver_pin_current(state, again, ierr, message)
        call assert_true(ierr /= 0, 'nothing is pinned in a folder that others can use')
        call file_set_permissions(root, int(o'700'), status)

        other = state//'/other'
        call folder_create(other, status)
        call link_create(root, other//'/driver-pins', status)
        call driver_pin_existing(other, pin%digest, pin%size, again, ierr, message)
        call assert_true(ierr /= 0, 'a symbolic link to the folder is refused')
        call driver_pin_current(other, again, ierr, message)
        call assert_true(ierr /= 0, 'nothing is pinned through a symbolic link')
        call driver_pin_current('', again, ierr, message)
        call assert_true(ierr /= 0, 'a session without a folder has no pin')
    end subroutine check_folder

    subroutine expect(accepted, what)
        logical, intent(in) :: accepted
        character(len=*), intent(in) :: what
        call driver_pin_existing(state, pin%digest, pin%size, again, ierr, message)
        call assert_true((ierr == 0) .eqv. accepted, what//': '//trim(message))
    end subroutine expect

    subroutine check_one_file(when)
        character(len=*), intent(in) :: when
        type(string_list_t) :: names
        integer, allocatable :: kinds(:)
        call folder_list(root, names, kinds, status)
        call assert_equal_integer(names%n, 1, 'no unfinished copy remains after '//when)
    end subroutine check_one_file

end program test_driver_pin
