module fo_format
    !! Formats a file with fortfmt.
    use fo_util, only: read_text_file_alloc
    use fortfmt, only: format_source
    implicit none
    private
    public :: format_file

contains

    subroutine format_file(path, exitcode, indentation, line_length)
        !! A file that cannot be read or formatted stays as it is, with exitcode 1.
        character(len=*), intent(in) :: path
        integer, intent(out) :: exitcode
        integer, intent(in), optional :: indentation !! default: that of the file
        integer, intent(in), optional :: line_length !! default 132, 0 breaks no line

        character(len=:), allocatable :: source, formatted, error
        integer :: unit

        call read_text_file_alloc(path, source, exitcode)
        if (exitcode /= 0) return
        call format_source(source, formatted, error, indentation, line_length)
        if (len(error) > 0) then
            exitcode = 1
            return
        end if
        if (len(formatted) == len(source) .and. formatted == source) return
        open (newunit=unit, file=trim(path), status='replace', access='stream', &
            form='unformatted', action='write', iostat=exitcode)
        if (exitcode /= 0) return
        write (unit, iostat=exitcode) formatted
        close (unit)
    end subroutine format_file

end module fo_format
