module fo_compdb
    !! compile_commands.json. The document is assembled in memory and written
    !! only when it changed, so an unchanged build neither spends time on it
    !! nor touches the file that editors watch.
    use fo_process, only: argv_push, argv_push_split, argv_push_split_nl
    use fortstd_string, only: string_t, builder_t
    implicit none
    private

    public :: compdb_write, compdb_write_commands

contains

    subroutine compdb_write(output_path, project_dir, sources, objects, n_sources, &
            compiler, base_flags, includes_flag, user_flags, source_flags)
        character(len=*), intent(in) :: output_path, project_dir
        character(len=*), intent(in) :: sources(:), objects(:)
        integer, intent(in) :: n_sources
        character(len=*), intent(in) :: compiler, base_flags
        character(len=*), intent(in) :: includes_flag, user_flags
        character(len=*), intent(in), optional :: source_flags(:)

        integer :: i, n_args
        character(len=:), allocatable :: packed
        type(builder_t) :: doc

        call doc%add('['//new_line('a'))
        do i = 1, n_sources
            n_args = 0
            if (allocated(packed)) deallocate (packed)
            call argv_push_split(packed, n_args, compiler)
            call argv_push(packed, n_args, '-c')
            call argv_push_split_nl(packed, n_args, includes_flag)
            call argv_push_split(packed, n_args, base_flags)
            if (present(source_flags)) then
                call argv_push_split(packed, n_args, source_flags(i))
            else
                call argv_push_split(packed, n_args, user_flags)
            end if
            call argv_push(packed, n_args, '-o')
            call argv_push(packed, n_args, trim(objects(i)))
            call argv_push(packed, n_args, trim(sources(i)))
            call doc%add(entry(trim(project_dir), trim(sources(i)), packed, i < n_sources))
        end do
        call doc%add(']'//new_line('a'))
        call write_if_changed(output_path, doc%str())
    end subroutine compdb_write

    subroutine compdb_write_commands(output_path, directory, files, commands)
        !! One entry per file; each command is the complete argv as
        !! newline-separated tokens (compiler first).
        character(len=*), intent(in) :: output_path, directory
        type(string_t), intent(in) :: files(:), commands(:)
        integer :: i, n_args
        character(len=:), allocatable :: packed
        type(builder_t) :: doc

        call doc%add('['//new_line('a'))
        do i = 1, size(files)
            n_args = 0
            if (allocated(packed)) deallocate (packed)
            call argv_push_split_nl(packed, n_args, commands(i)%s)
            call doc%add(entry(directory, files(i)%s, packed, i < size(files)))
        end do
        call doc%add(']'//new_line('a'))
        call write_if_changed(output_path, doc%str())
    end subroutine compdb_write_commands

    function entry(directory, file, packed, more) result(text)
        character(len=*), intent(in) :: directory, file, packed
        logical, intent(in) :: more
        character(len=:), allocatable :: text

        text = '  {"directory": '//json_string(directory)//', "file": '// &
            json_string(file)//', "arguments": '//json_argv(packed)//'}'
        if (more) text = text//','
        text = text//new_line('a')
    end function entry

    function json_argv(packed) result(text)
        character(len=*), intent(in) :: packed
        character(len=:), allocatable :: text
        integer :: i, start, n_written

        text = '['
        start = 1
        n_written = 0
        do i = 1, len(packed)
            if (packed(i:i) /= achar(0)) cycle
            if (i > start) then
                if (n_written > 0) text = text//', '
                text = text//json_string(packed(start:i - 1))
                n_written = n_written + 1
            end if
            start = i + 1
        end do
        text = text//']'
    end function json_argv

    function json_string(raw) result(text)
        !! JSON string literal of raw up to its trailing blanks; control
        !! characters other than tab are dropped.
        character(len=*), intent(in) :: raw
        character(len=:), allocatable :: text
        integer :: i, n
        logical :: plain

        n = len_trim(raw)
        plain = scan(raw(1:n), '"\'//char(9)) == 0
        if (plain) then
            do i = 1, n
                if (iachar(raw(i:i)) < 32) then
                    plain = .false.
                    exit
                end if
            end do
        end if
        if (plain) then
            text = '"'//raw(1:n)//'"'
            return
        end if
        text = '"'
        do i = 1, n
            select case (raw(i:i))
            case ('"')
                text = text//'\"'
            case ('\')
                text = text//'\\'
            case (char(9))
                text = text//'\t'
            case default
                if (iachar(raw(i:i)) >= 32) text = text//raw(i:i)
            end select
        end do
        text = text//'"'
    end function json_string

    subroutine write_if_changed(path, doc)
        character(len=*), intent(in) :: path, doc
        character(len=:), allocatable :: existing
        integer :: u, ios, n

        open (newunit=u, file=trim(path), access='stream', form='unformatted', &
            status='old', action='read', iostat=ios)
        if (ios == 0) then
            inquire (unit=u, size=n)
            if (n == len(doc)) then
                allocate (character(len=n) :: existing)
                read (u, iostat=ios) existing
                if (ios == 0 .and. existing == doc) then
                    close (u)
                    return
                end if
            end if
            close (u)
        end if
        open (newunit=u, file=trim(path), access='stream', form='unformatted', &
            status='replace', action='write', iostat=ios)
        if (ios /= 0) return
        write (u, iostat=ios) doc
        close (u)
    end subroutine write_if_changed

end module fo_compdb
