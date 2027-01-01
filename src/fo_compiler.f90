module fo_compiler
    !! What differs between compilers.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_files, only: stamp_of
    use fo_text, only: base_name, environment, LINE, stop_with, words
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: program_find, system_name, system_processor
    implicit none
    private

    integer, parameter :: GFORTRAN = 1, FLANG = 2, IFX = 3, NVFORTRAN = 4, FFC = 5, LFORTRAN = 6, OTHER = 7

    type, public :: compiler_t
        integer :: kind = GFORTRAN
        character(len=:), allocatable :: command, path
        character(len=:), allocatable :: c, cpp
        character(len=:), allocatable :: identity       ! version and file of both compilers
        character(len=:), allocatable :: files          ! stamps of the programs, see `compiler_check`
        type(string_list_t) :: base, profile, link
        logical :: is_debug = .false.
    end type compiler_t

    public :: compiler_choose, compiler_identify, compiler_modules

contains

    subroutine compiler_choose(c, name, profile, flags)
        !! `name` is a command or empty.
        type(compiler_t), intent(out) :: c
        character(len=*), intent(in) :: name, profile
        type(string_list_t), intent(in) :: flags
        character(len=:), allocatable :: kind, c_path
        type(status_t) :: status
        integer :: k
        c%command = name
        if (len(c%command) == 0) c%command = environment('FC')
        if (len(c%command) == 0 .or. c%command == 'f77') c%command = 'gfortran'
        c%c = environment('CC')
        if (len(c%c) == 0) c%c = 'gcc'
        c%cpp = environment('CXX')
        if (len(c%cpp) == 0) c%cpp = 'g++'
        call program_find(c%command, c%path, status)
        if (.not. status%ok()) call stop_with('no compiler ' // c%command)
        call program_find(c%c, c_path, status)
        if (.not. status%ok()) c_path = ''
        call stamp_of(c%path, c%files, 0_int64)
        call stamp_of(c_path, kind, 0_int64)
        c%files = c%path // ' ' // c%files // ' ' // c_path // ' ' // kind

        kind = base_name(c%command)
        if (index(kind, 'gfortran') > 0) then
            c%kind = GFORTRAN
        else if (index(kind, 'lfortran') > 0) then
            c%kind = LFORTRAN
        else if (index(kind, 'flang') > 0) then
            c%kind = FLANG
        else if (index(kind, 'ifx') > 0 .or. index(kind, 'ifort') > 0) then
            c%kind = IFX
        else if (index(kind, 'nvfortran') > 0) then
            c%kind = NVFORTRAN
        else if (index(kind, 'ffc') > 0) then
            c%kind = FFC
        else
            c%kind = OTHER
        end if

        do k = 1, flags%n
            if (flags%items(k)%s(1:min(2, len(flags%items(k)%s))) == '-g' .and. flags%items(k)%s /= '-g0') c%is_debug = .true.
        end do
        if (profile == 'debug' .or. profile == 'asan') c%is_debug = .true.
        select case (c%kind)
        case (GFORTRAN)
            call words('-ffree-line-length-none -pipe', c%base)
            select case (profile)
            case ('debug')
                ! the check for recursion knows no threads
                call words('-g -O0 -fcheck=all,no-recursion -fbacktrace', c%profile)
            case ('asan')
                call words('-g -O0 -fcheck=all,no-recursion -fbacktrace -fsanitize=address,undefined', c%profile)
            case ('release')
                call words('-O3 -funroll-loops', c%profile)
            end select
        case (FLANG)
            if (c%is_debug) call words('-g -O0', c%profile)
            if (profile == 'release') call words('-O3', c%profile)
        case (IFX)
            if (c%is_debug) call words('-g -O0 -check all -traceback', c%profile)
            if (profile == 'release') call words('-O3', c%profile)
        case (NVFORTRAN)
            if (c%is_debug) call words('-g -O0 -Mbounds -traceback', c%profile)
            if (profile == 'release') call words('-O3', c%profile)
        case (LFORTRAN)
            if (profile == 'release') call words('--fast', c%profile)
        case default
            if (profile == 'release') call words('-O3', c%profile)
        end select
        ! a program without code that nobody calls stays the same if such code changes
        if (any(c%kind == [GFORTRAN, FLANG]) .and. profile /= 'asan') then
            call words('-ffunction-sections -fdata-sections', c%base)
            if (system_name() == 'macos') then
                call words('-Wl,-dead_strip', c%link)
            else
                call words('-Wl,--gc-sections', c%link)
            end if
        end if
        do k = 1, flags%n
            call c%profile%push(flags%items(k)%s)
        end do
    end subroutine compiler_choose

    subroutine compiler_identify(c)
        !! Asks for the versions. Not needed while the files stay the same.
        type(compiler_t), intent(inout) :: c
        character(len=:), allocatable :: text, processor
        type(status_t) :: status
        integer :: k
        call first_line(c%path, text)
        c%identity = text
        call first_line(c%c, text)
        c%identity = c%identity // '; ' // text // '; ' // c%files
        do k = 1, c%profile%n
            if (index(c%profile%items(k)%s, 'native') == 0) cycle
            call system_processor(processor, status)
            c%identity = c%identity // '; ' // processor
            exit
        end do
        do k = 1, len(c%identity)
            if (c%identity(k:k) == LINE) c%identity(k:k) = ' '
        end do
    end subroutine compiler_identify

    subroutine first_line(program, text)
        character(len=*), intent(in) :: program
        character(len=:), allocatable, intent(out) :: text
        character(len=:), allocatable :: error
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        job%program = program
        call job%arguments%push('--version')
        call program_run(job, result, status, output=text, error=error, limit=20000000000_int64)
        if (.not. status%ok()) then
            text = ''
            return
        end if
        text = text(:index(text // LINE, LINE) - 1)
    end subroutine first_line

    subroutine compiler_modules(c, to, from, list)
        !! Options that write module files to one folder and read them from another.
        type(compiler_t), intent(in) :: c
        character(len=*), intent(in) :: to, from
        type(string_list_t), intent(inout) :: list
        select case (c%kind)
        case (IFX, NVFORTRAN)
            call list%push('-module')
        case (FLANG)
            call list%push('-module-dir')
        case default
            ! gfortran does not read from -J first, so a file would find the last build of a module that it holds itself
            call list%push('-I' // to)
            call list%push('-J')
        end select
        call list%push(to)
        call list%push('-I' // from)
    end subroutine compiler_modules

end module fo_compiler
