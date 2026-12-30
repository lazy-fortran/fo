module fo_text
    !! Small helpers for names, lists and messages.
    use, intrinsic :: iso_fortran_env, only: error_unit, int64, output_unit
    use fortstd_string, only: string_list_t, split
    implicit none
    private
    character, parameter, public :: LINE = achar(10)
    public :: base_name, folder_of, stem, joined, words, append, matches, environment, stop_with, say, seconds, natural

contains

    pure function base_name(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name
        name = path(index(path, '/', back=.true.) + 1:)
    end function base_name

    pure function folder_of(path) result(folder)
        !! With the last "/", or empty.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: folder
        folder = path(:index(path, '/', back=.true.))
    end function folder_of

    pure function stem(path) result(name)
        !! The file name without its ending.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name
        integer :: dot
        name = base_name(path)
        dot = index(name, '.', back=.true.)
        if (dot > 1) name = name(:dot - 1)
    end function stem

    pure function joined(folder, name) result(path)
        character(len=*), intent(in) :: folder, name
        character(len=:), allocatable :: path
        if (name(1:min(1, len(name))) == '/') then
            path = name
        else if (len(folder) == 0 .or. folder == '.') then
            path = name
        else if (name == '.' .or. len(name) == 0) then
            path = folder
        else if (folder(len(folder):) == '/') then
            path = folder // name
        else
            path = folder // '/' // name
        end if
        do while (index(path, '/./') > 0)
            path = path(:index(path, '/./')) // path(index(path, '/./') + 3:)
        end do
        if (len(path) > 2) then
            if (path(1:2) == './') path = path(3:)
        end if
    end function joined

    subroutine words(text, list)
        !! Appends what stands between blanks.
        character(len=*), intent(in) :: text
        type(string_list_t), intent(inout) :: list
        type(string_list_t) :: parts
        integer :: k
        parts = split(text, ' ')
        do k = 1, parts%n
            if (len_trim(parts%items(k)%s) > 0) call list%push(trim(parts%items(k)%s))
        end do
    end subroutine words

    subroutine append(list, more)
        type(string_list_t), intent(inout) :: list
        type(string_list_t), intent(in) :: more
        integer :: k
        do k = 1, more%n
            call list%push(more%items(k)%s)
        end do
    end subroutine append

    pure recursive logical function matches(name, pattern) result(yes)
        !! `*` stands for any text.
        character(len=*), intent(in) :: name, pattern
        integer :: k, star
        star = index(pattern, '*')
        if (star == 0) then
            yes = name == pattern .and. len(name) == len(pattern)
            return
        end if
        yes = .false.
        if (len(name) < star - 1) return
        if (name(:star - 1) /= pattern(:star - 1)) return
        do k = star, len(name) + 1
            yes = matches(name(k:), pattern(star + 1:))
            if (yes) return
        end do
    end function matches

    function environment(name) result(value)
        !! Empty if it is not set.
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: value
        integer :: n, status
        call get_environment_variable(name, length=n, status=status)
        if (status /= 0) n = 0
        allocate (character(len=n) :: value)
        if (n > 0) call get_environment_variable(name, value)
    end function environment

    subroutine say(text)
        character(len=*), intent(in) :: text
        write (output_unit, '(a)') text
        flush (output_unit)
    end subroutine say

    subroutine stop_with(message, code)
        character(len=*), intent(in) :: message
        integer, intent(in), optional :: code
        integer :: c
        flush (output_unit)
        write (error_unit, '(a)') 'fo: ' // message
        c = 2
        if (present(code)) c = code
        stop c, quiet = .true.
    end subroutine stop_with

    pure function seconds(time) result(text)
        !! Nanoseconds as seconds.
        integer(int64), intent(in) :: time
        character(len=:), allocatable :: text
        character(len=20) :: digits
        write (digits, '(f20.2)') real(time)/1e9
        text = trim(adjustl(digits))
        if (text(1:1) == '.') text = '0' // text
        text = text // ' s'
    end function seconds

    pure integer(int64) function natural(text) result(number)
        !! -1 if it is none.
        character(len=*), intent(in) :: text
        integer :: status
        number = -1
        if (len_trim(text) == 0 .or. verify(trim(text), '0123456789') > 0) return
        read (text, *, iostat=status) number
        if (status /= 0) number = -1
    end function natural

end module fo_text
