module fo_language
    !! The rules of the language, which fortcheck checks: every mistake in one
    !! run, also those that gfortran lets pass. A file is checked together with
    !! the sources of the modules it uses.
    use fo_lint, only: collect_dependency_sources
    use fo_scan, only: scan_file_cached, scan_source, scan_unit_t
    use fo_source_files, only: source_files
    use fortcheck, only: check_files, check_options_t, message_t, message_text
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: program_own
    use fortcheck_worker, only: run_worker
    implicit none
    private
    public :: language_check, language_check_document, language_work, message_t, message_text

    character(len=*), parameter :: WORK = '__check-language'

contains

    subroutine language_work()
        !! Does the work and ends the program if `check_files` has started it.
        type(string_list_t) :: arguments

        call program_arguments(arguments)
        if (arguments%n < 2) return
        if (arguments%items(1)%s == WORK) call run_worker(2)
    end subroutine language_work

    subroutine language_check(root, files, messages, is_complete, reason)
        !! `files`: with absolute paths, below the folder `root` of the project.
        !! Without `is_complete` there can be more mistakes. `reason`: why the
        !! check was not possible, or empty.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(in) :: files
        type(message_t), allocatable, intent(out) :: messages(:)
        logical, intent(out) :: is_complete
        character(len=:), allocatable, intent(out) :: reason

        call check(root, files, check_options_t(), messages, is_complete, reason)
    end subroutine language_check

    subroutine language_check_document(root, file, text, messages, reason)
        !! The file as an editor has it.
        character(len=*), intent(in) :: root, file, text
        type(message_t), allocatable, intent(out) :: messages(:)
        character(len=:), allocatable, intent(out) :: reason
        type(check_options_t) :: options
        type(string_list_t) :: files
        logical :: is_complete

        options%input%open_file = file
        options%input%open_text = text
        call files%push(file)
        call check(root, files, options, messages, is_complete, reason)
    end subroutine language_check_document

    subroutine check(root, files, options, messages, is_complete, reason)
        character(len=*), intent(in) :: root
        type(string_list_t), intent(in) :: files
        type(check_options_t), intent(in) :: options
        type(message_t), allocatable, intent(out) :: messages(:)
        logical, intent(out) :: is_complete
        character(len=:), allocatable, intent(out) :: reason
        type(check_options_t) :: chosen
        type(string_list_t) :: all, missing
        type(message_t), allocatable :: found(:)
        type(status_t) :: status
        integer :: i

        chosen = options
        chosen%input%language = 'gnu'           ! what the compiler accepts too
        reason = ''
        is_complete = .false.
        call program_own(chosen%program, status)
        call chosen%arguments%push(WORK)
        if (status%ok()) then
            all = with_modules(root, files, options)
            call check_files(all, chosen, found, missing, is_complete, status)
        end if
        if (.not. status%ok()) reason = status%message
        allocate (messages(0))
        if (.not. allocated(found)) return
        do i = 1, size(found)
            if (files%has(found(i)%file)) messages = [messages, found(i)]
        end do
    end subroutine check

    function with_modules(root, files, options) result(all)
        !! `files` and the sources of the modules they need, first those of the
        !! project, then those of its dependencies.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(in) :: files
        type(check_options_t), intent(in) :: options
        type(string_list_t) :: all
        type(string_list_t) :: known, needed
        character(len=512), allocatable :: dependencies(:)
        integer :: i, n, status

        all = files
        do i = 1, files%n
            call add_needs(files%items(i)%s, options, needed)
        end do
        if (needed%n == 0) return
        call source_files(root, known, status)
        call add_providers(known, options, needed, all)
        if (needed%n == 0) return
        call collect_dependency_sources(root, dependencies, n)
        known = string_list_t()
        do i = 1, n
            call known%push(trim(dependencies(i)))
        end do
        call add_providers(known, options, needed, all)
    end function with_modules

    subroutine add_providers(known, options, needed, all)
        !! What none of the files `known` has stays in `needed`.
        type(string_list_t), intent(in) :: known
        type(check_options_t), intent(in) :: options
        type(string_list_t), intent(inout) :: needed, all
        type(scan_unit_t), allocatable :: units(:)
        type(string_list_t) :: left
        integer :: at, i, status

        allocate (units(known%n))
        do i = 1, known%n
            call scan_file_cached(known%items(i)%s, units(i), status)
        end do
        at = 0
        do while (at < needed%n)
            at = at + 1
            do i = 1, known%n
                if (provides(units(i), needed%items(at)%s)) exit
            end do
            if (i > known%n) then
                call left%push(needed%items(at)%s)
            else if (.not. all%has(known%items(i)%s)) then
                call all%push(known%items(i)%s)
                call add_needs(known%items(i)%s, options, needed)
            end if
        end do
        needed = left
    end subroutine add_providers

    subroutine add_needs(file, options, needed)
        character(len=*), intent(in) :: file
        type(check_options_t), intent(in) :: options
        type(string_list_t), intent(inout) :: needed
        type(scan_unit_t) :: unit
        integer :: i, status

        if (is_open(file, options)) then
            call scan_source(options%input%open_text, file, unit)
        else
            call scan_file_cached(file, unit, status)
        end if
        do i = 1, unit%n_deps
            if (.not. needed%has(trim(unit%deps(i)))) call needed%push(trim(unit%deps(i)))
        end do
    end subroutine add_needs

    pure logical function is_open(file, options)
        character(len=*), intent(in) :: file
        type(check_options_t), intent(in) :: options

        is_open = .false.
        if (allocated(options%input%open_file)) is_open = file == options%input%open_file
    end function is_open

    pure logical function provides(unit, name)
        type(scan_unit_t), intent(in) :: unit
        character(len=*), intent(in) :: name

        !! A submodule can be the parent of another one.
        provides = unit%defines_module
        if (allocated(unit%smods)) provides = provides .or. size(unit%smods) > 0
        provides = provides .and. unit%module_name == name
        if (allocated(unit%additional_modules)) &
            provides = provides .or. any(unit%additional_modules == name)
    end function provides

end module fo_language
