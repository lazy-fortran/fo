module fo_language
    !! The rules of the language, which fortcheck checks: every mistake in one
    !! run, also those that gfortran lets pass. A file is checked together with
    !! the sources of the modules it uses.
    use fo_fmt, only: git_changed_lines, write_git_changed_source_list
    use fo_fpm_config, only: fpm_config_parse, fpm_config_t
    use fo_lint, only: collect_dependency_sources, is_test_source, project_test_dir
    use fo_scan, only: scan_file_cached, scan_source, scan_unit_t
    use fo_source_files, only: source_files
    use fo_util, only: delete_tmpfile, make_tmpfile
    use fortcheck, only: check_files, check_options_t, message_t, message_text
    use fortstd_program, only: program_arguments
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t
    use fortstd_system, only: KIND_FOLDER, file_exists, folder_list, program_own
    use fortcheck_worker, only: run_worker
    implicit none
    private
    public :: is_unproven, project_is_strict
    public :: check_changed, language_check, language_check_document, language_work, message_t, message_text

    character(len=*), parameter :: WORK = '__check-language'

contains

    subroutine language_work()
        !! Does the work and ends the program if `check_files` has started it.
        type(string_list_t) :: arguments

        if (.not. is_worker()) return
        call program_arguments(arguments)
        if (arguments%n > 1) call run_worker(2)
    end subroutine language_work

    logical function is_worker()
        type(string_list_t) :: arguments

        call program_arguments(arguments)
        is_worker = arguments%n > 0
        if (is_worker) is_worker = arguments%items(1)%s == WORK
    end function is_worker

    subroutine language_check(root, files, messages, is_complete, reason, advice, &
            is_strict)
        !! `files`: with absolute paths, below the folder `root` of the project.
        !! Without `is_complete` there can be more mistakes. `reason`: why the
        !! check was not possible, or empty. `advice`: what is no mistake but
        !! better changed, not for generated files.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(in) :: files
        type(message_t), allocatable, intent(out) :: messages(:)
        logical, intent(out) :: is_complete
        character(len=:), allocatable, intent(out) :: reason
        type(message_t), allocatable, intent(out), optional :: advice(:)
        !! Advice about every place that is not proven to be right too.
        logical, intent(in), optional :: is_strict
        type(message_t), allocatable :: all(:)
        type(check_options_t) :: options

        if (present(is_strict)) options%is_strict = is_strict
        call check(root, files, options, all, is_complete, reason)
        messages = pack(all, .not. all%is_advice)
        if (present(advice)) advice = pack(all, all%is_advice)
    end subroutine language_check

    subroutine check_changed(root, findings, reason)
        !! What `fo lint` says without the compiler, in the files that differ
        !! from the last commit. Without git: in all files. Places that are not
        !! proven to be right count in the changed lines only, so that old code
        !! does not hide them. `reason`: what was not checked and why, or empty.
        character(len=*), intent(in) :: root
        type(message_t), allocatable, intent(out) :: findings(:)
        character(len=:), allocatable, intent(out) :: reason
        type(string_list_t) :: files
        type(check_options_t) :: options
        character(len=512) :: list, line
        integer :: unit, status, count
        logical :: is_git, is_complete

        call make_tmpfile('fo-changed-files', list)
        call write_git_changed_source_list(root, list, is_git, count)
        if (is_git) then
            open (newunit=unit, file=trim(list), status='old', iostat=status)
            do while (status == 0)
                read (unit, '(a)', iostat=status) line
                if (status /= 0) exit
                if (.not. files%has(trim(line))) call files%push(trim(line))
            end do
            close (unit)
        else
            call source_files(root, files, status)
        end if
        call delete_tmpfile(list)
        if (files%n > 0) then
            options%is_strict = is_git .and. project_is_strict(root)
            call check(root, files, options, findings, is_complete, reason)
            if (options%is_strict) call leave_out_old_places(findings)
        else
            allocate (findings(0))
            reason = ''
        end if
    end subroutine check_changed

    subroutine leave_out_old_places(findings)
        type(message_t), allocatable, intent(inout) :: findings(:)
        logical, allocatable :: is_wanted(:), added(:)
        character(len=:), allocatable :: file
        logical :: is_known
        integer :: i, ierr

        allocate (is_wanted(size(findings)), added(0))
        file = ''
        is_known = .false.
        do i = 1, size(findings)
            is_wanted(i) = .not. is_unproven(findings(i))
            if (is_wanted(i)) cycle
            if (findings(i)%file /= file) then
                file = findings(i)%file
                call git_changed_lines(file, added, is_known, ierr)
            end if
            is_wanted(i) = .not. is_known
            if (is_known .and. findings(i)%line <= size(added)) is_wanted(i) = added(findings(i)%line)
        end do
        findings = pack(findings, is_wanted)
    end subroutine leave_out_old_places

    elemental logical function is_unproven(message)
        !! Only the strict check says this: the place is perhaps right.
        type(message_t), intent(in) :: message

        is_unproven = .false.
        if (.not. message%is_advice) return
        is_unproven = any(message%rule == [character(len=12) :: 'not-proven', 'unsafe', 'missing-case'])
        if (message%rule == 'aliasing') is_unproven = index(message%reason, 'perhaps') == 1
    end function is_unproven

    logical function project_is_strict(root)
        !! Unless `strict = false` stands in [extra.fo] of fpm.toml.
        character(len=*), intent(in) :: root
        type(fpm_config_t) :: config
        integer :: status

        project_is_strict = .true.
        if (.not. file_exists(root//'/fpm.toml')) return
        call fpm_config_parse(root, config, status)
        if (status == 0) project_is_strict = config%strict
    end function project_is_strict

    subroutine language_check_document(root, file, text, messages, reason)
        !! The file as an editor has it. The messages contain the advice.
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
        type(string_list_t) :: all, missing, unread
        type(message_t), allocatable :: found(:)
        type(status_t) :: status
        character(len=256) :: test_folder
        integer :: i

        chosen = options
        reason = ''
        is_complete = .false.
        if (is_worker()) then
            ! Without this, a program that never calls language_work starts
            ! itself again and again.
            allocate (messages(0))
            reason = 'this program does not call language_work at its start'
            return
        end if
        call program_own(chosen%program, status)
        call chosen%arguments%push(WORK)
        if (status%ok()) then
            all = with_modules(root, files, options)
            call project_test_dir(root, test_folder)
            do i = 1, all%n
                if (is_test_source(root, all%items(i)%s, test_folder)) &
                    call chosen%tests%push(all%items(i)%s)
            end do
            call add_include_folders(root, chosen%input%folders)
            call add_macros(all, chosen%input%macros)
            call check_files(all, chosen, found, missing, unread, is_complete, status)
        end if
        if (.not. status%ok()) reason = status%message
        do i = 1, unread%n
            if (len(reason) > 0) reason = reason//new_line('a')
            reason = reason//unread%items(i)%s
        end do
        if (.not. allocated(found)) allocate (found(0))
        messages = pack(found, [(files%has(found(i)%file), i=1, size(found))])       ! not of a dependency
        if (is_complete .or. size(messages) > 0 .or. size(found) == 0) return
        reason = 'stopped by errors in other files, such as '//message_text(found(1))
    end subroutine check

    recursive subroutine add_include_folders(root, folders, is_part)
        !! The build knows where included files are. Without it, each folder of
        !! the project and its dependencies that has one is searched.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(inout) :: folders
        logical, intent(in), optional :: is_part        !! `root` is a folder with dependencies
        character(len=*), parameter :: ENDINGS(6) = [character(len=5) :: &
            '.inc', '.h', '.fh', '.fpp', '.FPP', '.fypp']
        type(string_list_t) :: names
        type(status_t) :: status
        integer, allocatable :: kinds(:)
        integer :: i, dot

        call folder_list(root, names, kinds, status)
        if (.not. status%ok()) return
        do i = 1, names%n
            associate (name => names%items(i)%s)
                if (kinds(i) == KIND_FOLDER) then
                    if (index(name, '.') == 1) cycle
                    if (name == 'build' .and. .not. present(is_part)) then
                        call add_include_folders(root//'/build/dependencies', folders, .true.)
                        call add_include_folders(root//'/build/_deps', folders, .true.)
                    else if (index(name, 'build') /= 1) then
                        call add_include_folders(root//'/'//name, folders, is_part)
                    end if
                else
                    dot = index(name, '.', back=.true.)
                    if (dot == 0) cycle
                    if (any(ENDINGS == name(dot:)) .and. .not. folders%has(root)) &
                        call folders%push(root)
                end if
            end associate
        end do
    end subroutine add_include_folders

    subroutine add_macros(files, macros)
        !! Those of the packages that the files belong to. Without them the
        !! branches of another system are checked.
        type(string_list_t), intent(in) :: files
        type(string_list_t), intent(inout) :: macros
        type(string_list_t) :: known
        type(fpm_config_t) :: config
        character(len=:), allocatable :: folder
        integer :: i, k, status

        do i = 1, files%n
            folder = files%items(i)%s
            do
                folder = folder(:index(folder, '/', back=.true.) - 1)
                if (len(folder) == 0) exit
                if (known%has(folder)) exit
                call known%push(folder)
                if (.not. file_exists(folder//'/fpm.toml')) cycle
                call fpm_config_parse(folder, config, status)
                if (status /= 0) exit
                do k = 1, config%n_flags
                    associate (flag => config%flags(k))
                        if (flag(:2) == '-D' .and. .not. macros%has(trim(flag(3:)))) &
                            call macros%push(trim(flag(3:)))
                    end associate
                end do
                exit
            end do
        end do
    end subroutine add_macros

    function with_modules(root, files, options) result(all)
        !! `files` and the sources of the modules they need, first those of the
        !! project, then those of its dependencies.
        character(len=*), intent(in) :: root
        type(string_list_t), intent(in) :: files
        type(check_options_t), intent(in) :: options
        type(string_list_t) :: all
        type(string_list_t) :: known, needed
        character(len=512), allocatable :: dependencies(:)
        integer :: i, n, ignored

        all = files
        do i = 1, files%n
            call add_needs(files%items(i)%s, options, needed)
        end do
        if (needed%n == 0) return
        ! Without a file, its modules are unknown, and nothing is said about them.
        call source_files(root, known, ignored)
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
        integer :: at, i, ignored

        allocate (units(known%n))
        do i = 1, known%n
            call scan_file_cached(known%items(i)%s, units(i), ignored)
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
        integer :: i, ignored

        if (is_open(file, options)) then
            call scan_source(options%input%open_text, file, unit)
        else
            call scan_file_cached(file, unit, ignored)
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
