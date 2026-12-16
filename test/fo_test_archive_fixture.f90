! The tools/ar symlink re-enters the test executable in this mode. After the
! real archiver writes an archive, the fixture damages that archive as the
! selected mode asks, so fo's member check sees a real bad archive.
module fo_test_archive_fixture
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_process, only: process_exit
    use fo_test_harness, only: string_list_t, process_result_t, list_add, run_process, &
        write_text, remove_tree
    implicit none
    private

    integer, parameter :: MAX_LINE = 1024
    integer, parameter :: MAX_ARGUMENT = 16384
    public :: archive_fixture_main, archive_fixture_exit

contains

    integer function archive_fixture_main(real_ar) result(exit_code)
        character(len=*), intent(in) :: real_ar
        character(len=MAX_LINE) :: archive_path, object_path, operation, mode, platform
        integer :: argument_status

        exit_code = 64
        if (command_argument_count() < 1) return
        call get_command_argument(1, operation, status=argument_status)
        if (argument_status /= 0) return
        exit_code = run_native_ar(real_ar)
        if (exit_code /= 0 .or. trim(operation) /= 'rcs') return
        mode = ''
        platform = ''
        call get_environment_variable('FO_ARCHIVE_MEMBER_MODE', mode)
        call get_environment_variable('FO_ARCHIVE_PLATFORM', platform)
        exit_code = 64
        if (command_argument_count() < 3) return
        call get_command_argument(2, archive_path, status=argument_status)
        if (argument_status /= 0) return
        call get_command_argument(3, object_path, status=argument_status)
        if (argument_status /= 0) return
        exit_code = 0
        select case (trim(mode))
        case ('truncate')
            call truncate_archive(trim(archive_path), exit_code)
        case ('corrupt-member')
            call corrupt_object(trim(object_path), exit_code)
        case ('extra-object', 'extra-payload')
            ! Apple ar drops or rejects a member that is not Mach-O, so the
            ! member is appended to the archive directly there.
            if (trim(mode) == 'extra-object') then
                object_path = 'injected-extra.o'
            else
                object_path = 'injected-payload.dat'
            end if
            if (trim(platform) == 'Darwin') then
                call append_raw_member(trim(archive_path), trim(object_path), exit_code)
            else
                exit_code = append_member(real_ar, trim(archive_path), trim(object_path))
            end if
        case ('apple-index')
            ! Apple ar writes this index member itself; elsewhere add one.
            if (trim(platform) /= 'Darwin') exit_code = append_member(real_ar, &
                trim(archive_path), '__.SYMDEF SORTED')
        case ('missing')
            exit_code = run_ar(real_ar, 'd', trim(archive_path), base_name(object_path))
        case ('duplicate')
            exit_code = run_ar(real_ar, 'q', trim(archive_path), trim(object_path))
        end select
    end function archive_fixture_main

    subroutine archive_fixture_exit(exit_code)
        integer, intent(in) :: exit_code

        flush (output_unit)
        call process_exit(exit_code)
    end subroutine archive_fixture_exit

    integer function run_native_ar(real_ar) result(exit_code)
        character(len=*), intent(in) :: real_ar
        character(:), allocatable :: argument
        type(string_list_t) :: command
        integer :: i, length, status

        exit_code = 125
        call list_add(command, real_ar)
        do i = 1, command_argument_count()
            call get_command_argument(i, length=length, status=status)
            if (status /= 0 .or. length > MAX_ARGUMENT) return
            allocate(character(len=length) :: argument)
            call get_command_argument(i, argument, status=status)
            if (status /= 0) return
            call list_add(command, argument)
            deallocate(argument)
        end do
        exit_code = run_command(command)
    end function run_native_ar

    integer function run_ar(real_ar, operation, archive_path, member) result(exit_code)
        character(len=*), intent(in) :: real_ar, operation, archive_path, member
        type(string_list_t) :: command

        call list_add(command, real_ar)
        call list_add(command, operation)
        call list_add(command, archive_path)
        call list_add(command, member)
        exit_code = run_command(command)
    end function run_ar

    integer function run_command(command) result(exit_code)
        type(string_list_t), intent(in) :: command
        type(process_result_t) :: result

        exit_code = 125
        call run_process(command, '.', result)
        if (result%runner_failed .or. .not. result%reaped) return
        write(output_unit, '(a)', advance='no') result%stdout
        write(error_unit, '(a)', advance='no') result%stderr
        if (result%term_signal > 0) then
            exit_code = 128 + result%term_signal
        else
            exit_code = result%exit_code
        end if
    end function run_command

    integer function append_member(real_ar, archive_path, name) result(exit_code)
        character(len=*), intent(in) :: real_ar, archive_path, name
        character(:), allocatable :: directory

        directory = archive_path//'.fixture-member'
        call write_text(directory//'/'//name, 'not an object'//new_line('a'))
        exit_code = run_ar(real_ar, 'q', archive_path, directory//'/'//name)
        call remove_tree(directory)
    end function append_member

    subroutine append_raw_member(archive_path, name, status)
        !! Append a BSD archive member "#1/<length>" whose name precedes its data.
        character(len=*), intent(in) :: archive_path, name
        integer, intent(out) :: status
        character(len=*), parameter :: data = 'not an object'//achar(10)
        character(len=60) :: header
        character(len=16) :: field
        integer :: unit, io_status, size

        size = len(name) + len(data)
        header = repeat(' ', 60)
        write (field, '(a,i0)') '#1/', len(name)
        header(1:16) = field
        header(17:28) = '0'
        header(29:34) = '0'
        header(35:40) = '0'
        header(41:48) = '100644'
        write (header(49:58), '(i0)') size
        header(59:60) = '`'//achar(10)
        status = 125
        open (newunit=unit, file=archive_path, access='stream', form='unformatted', &
              status='old', position='append', action='write', iostat=io_status)
        if (io_status /= 0) return
        write (unit, iostat=io_status) header, name, data
        if (io_status == 0 .and. mod(size, 2) == 1) &
            write (unit, iostat=io_status) achar(10)
        close (unit)
        if (io_status == 0) status = 0
    end subroutine append_raw_member

    function base_name(path) result(name)
        character(len=*), intent(in) :: path
        character(:), allocatable :: name

        name = trim(path(index(trim(path), '/', back=.true.) + 1:))
    end function base_name

    subroutine truncate_archive(path, status)
        character(len=*), intent(in) :: path
        integer, intent(out) :: status
        character(len=32) :: prefix
        integer :: unit, io_status

        status = 125
        ! Keep the native magic and only part of the first 60-byte member header.
        open (newunit=unit, file=trim(path), access='stream', &
            form='unformatted', status='old', action='read', iostat=io_status)
        if (io_status /= 0) return
        read (unit, iostat=io_status) prefix
        close (unit)
        if (io_status /= 0) return
        open (newunit=unit, file=trim(path), access='stream', &
            form='unformatted', status='replace', action='write', iostat=io_status)
        if (io_status /= 0) return
        write (unit, iostat=io_status) prefix
        close (unit, iostat=status)
        if (io_status /= 0) status = 125
    end subroutine truncate_archive

    subroutine corrupt_object(path, status)
        character(len=*), intent(in) :: path
        integer, intent(out) :: status
        integer :: unit, io_status

        status = 125
        open (newunit=unit, file=trim(path), access='stream', &
            form='unformatted', status='replace', action='write', iostat=io_status)
        if (io_status /= 0) return
        write (unit, iostat=io_status) '!<arch>'//achar(10)
        close (unit, iostat=status)
        if (io_status /= 0) status = 125
    end subroutine corrupt_object

end module fo_test_archive_fixture
