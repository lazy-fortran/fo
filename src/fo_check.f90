module fo_check
    !! Formatting by fortfmt and the check of the language by fortcheck. Both
    !! are programs of their own, looked for beside fo and in PATH.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_build, only: build_includes_of, build_t
    use fo_fetch, only: git
    use fo_files, only: files_hash, is_fortran, list_tree, stamp_of
    use fo_store, only: product_t, store_find, store_note, store_open
    use fo_text, only: append, folder_of, joined, LINE, say, stop_with, words
    use fortstd_hash, only: sha256_string
    use fortstd_map, only: str_map_t
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, split, to_lower
    use fortstd_system, only: file_exists, file_is_program, file_read_all, folder_exists, program_find, program_own
    implicit none
    private

    public :: format_files, lint_files, choose_files, tool

contains

    subroutine tool(name, path)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: path
        character(len=:), allocatable :: own
        type(status_t) :: status
        call program_own(own, status)
        path = folder_of(own) // name
        if (file_is_program(path)) return
        call program_find(name, path, status)
        if (.not. status%ok()) call stop_with(name // ' is missing. `fo install` in its repository puts it beside fo.')
    end subroutine tool

    subroutine choose_files(paths, changed_only, files)
        !! Fortran files of the project, or those below `paths`, without
        !! generated ones. With `changed_only` those that differ from the last commit.
        type(string_list_t), intent(in) :: paths
        logical, intent(in) :: changed_only
        type(string_list_t), intent(out) :: files
        type(string_list_t) :: all, lines
        character(len=:), allocatable :: output, text, start
        type(status_t) :: status
        logical :: ok
        integer :: k
        if (changed_only) then
            call git('', 'status --porcelain --untracked-files=all --no-renames', output, ok)
            if (.not. ok) call stop_with('git: ' // output)
            lines = split(output, LINE)
            call git('', 'rev-parse --show-prefix', start, ok)
            if (len(start) > 0) start = start(:len(start) - 1)
            do k = 1, lines%n
                if (len(lines%items(k)%s) < 4) cycle
                text = lines%items(k)%s(4:)
                if (index(text, start) /= 1) cycle
                call all%push(text(len(start) + 1:))
            end do
        else if (paths%n == 0) then
            call list_tree('', all)
        else
            do k = 1, paths%n
                if (folder_exists(paths%items(k)%s)) then
                    call list_tree(joined('', paths%items(k)%s), all)
                else if (file_exists(paths%items(k)%s)) then
                    call all%push(paths%items(k)%s)
                else
                    call stop_with('no file ' // paths%items(k)%s)
                end if
            end do
        end if
        do k = 1, all%n
            if (.not. is_fortran(all%items(k)%s)) cycle
            if (.not. file_exists(all%items(k)%s)) cycle
            call file_read_all(all%items(k)%s, text, status)
            if (.not. status%ok()) cycle
            if (is_generated(text)) cycle
            call files%push(all%items(k)%s)
        end do
        call files%sort()
    end subroutine choose_files

    logical function is_generated(text)
        !! One of the first five lines is a comment that says so.
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: one
        integer :: first, last, k
        is_generated = .false.
        first = 1
        do k = 1, 5
            if (first > len(text)) return
            last = first + index(text(first:) // LINE, LINE) - 2
            one = to_lower(adjustl(text(first:last)))
            first = last + 2
            if (len(one) == 0) cycle
            if (one(1:1) /= '!') cycle
            if (index(one, 'generated') == 0 .or. index(one, 'do not edit') == 0) cycle
            is_generated = .true.
            return
        end do
    end function is_generated

    subroutine format_files(files, checks_only, ok)
        type(string_list_t), intent(in) :: files
        logical, intent(in) :: checks_only
        logical, intent(out) :: ok
        type(string_list_t) :: options
        character(len=:), allocatable :: path, text, config
        type(status_t) :: status
        ok = .true.
        if (files%n == 0) return
        config = '.fprettify'
        if (.not. file_exists(config)) config = '.fprettify.rc'
        call file_read_all(config, text, status)
        if (status%ok()) then
            call program_find('fprettify', path, status)
            if (.not. status%ok()) call stop_with('the project has ' // config // ' but there is no fprettify')
            if (checks_only) call options%push('--diff')
            call options%push('-c')
            call options%push(config)
        else
            call tool('fortfmt', path)
            if (checks_only) call options%push('--check')
        end if
        call append(options, files)
        call run(path, options, text, ok)
        if (len(text) > 0) then
            if (checks_only .and. status%ok()) ok = .false.
            call say(text(:len(text) - 1))
        end if
    end subroutine format_files

    subroutine lint_files(b, files, ok)
        !! Checks the files together with the sources of all modules they use.
        type(build_t), intent(inout) :: b
        type(string_list_t), intent(in) :: files
        logical, intent(out) :: ok
        type(string_list_t) :: options, macros, included
        type(product_t), allocatable :: products(:)
        character(len=64) :: key
        integer, allocatable :: which(:)
        logical :: found, has_crashed
        type(str_map_t) :: asked
        character(len=:), allocatable :: path, text, read
        logical, allocatable :: is_in(:)
        integer, allocatable :: stack(:)
        integer :: k, i, p, top
        ok = .true.
        if (files%n == 0) return
        call tool('fortcheck', path)
        do k = 1, files%n
            call asked%set(files%items(k)%s, 1_int64)
        end do
        allocate (is_in(b%n_sources), source=.false.)
        allocate (stack(b%n_sources))
        top = 0
        do i = 1, b%n_sources
            if (asked%has(b%files%at(b%sources(i))%path)) call enter(i)
        end do
        do while (top > 0)
            i = stack(top)
            top = top - 1
            call enter_used(b%files%at(b%sources(i))%uses)
        end do
        do p = 1, size(b%packages)
            do k = 1, b%packages(p)%includes%n
                call options%push('-I')
                call options%push(b%packages(p)%includes%items(k)%s)
            end do
            do k = 1, b%packages(p)%sources%n
                call options%push('-I')
                call options%push(b%packages(p)%sources%items(k)%s)
            end do
            do k = 1, b%packages(p)%macros%n
                if (macros%has(b%packages(p)%macros%items(k)%s)) cycle
                call macros%push(b%packages(p)%macros%items(k)%s)
                call options%push('-D')
                call options%push(b%packages(p)%macros%items(k)%s)
            end do
        end do
        do i = 1, b%n_sources
            if (.not. is_in(i)) cycle
            associate (name => b%files%at(b%sources(i))%path)
                if (.not. asked%has(name)) call options%push('--use')
                call options%push(name)
            end associate
            call build_includes_of(b, b%sources(i), b%package_of(i), included)
        end do
        ! the same files again have the same mistakes
        which = pack(b%sources(:b%n_sources), is_in)
        do i = 1, included%n
            call b%files%look(included%items(i)%s, k)
            which = [which, k]
        end do
        call files_hash(b%files, which)
        call stamp_of(path, read, 0_int64)
        read = 'lint 1' // LINE // path // read // LINE // options%join(LINE) // LINE
        do i = 1, size(which)
            read = read // b%files%at(which(i))%path // ' ' // b%files%at(which(i))%hash // LINE
        end do
        key = sha256_string(read)
        call store_open()
        call store_find(key, products, text, found)
        if (found) then
            ok = text(1:1) == '0'
            text = text(2:)
        else
            call run(path, options, text, ok, has_crashed)
            if (.not. has_crashed) call store_note(key, merge('0', '1', ok) // text)
        end if
        if (len(text) > 0) call say(text(:len(text) - 1))

    contains

        subroutine enter(i)
            integer, intent(in) :: i
            if (is_in(i)) return
            is_in(i) = .true.
            top = top + 1
            stack(top) = i
        end subroutine enter

        subroutine enter_used(uses)
            character(len=*), intent(in) :: uses
            type(string_list_t) :: names
            integer(int64) :: v
            integer :: m
            call words(uses, names)
            do m = 1, names%n
                if (b%modules%get(names%items(m)%s, v)) call enter(int(v))
            end do
        end subroutine enter_used

    end subroutine lint_files

    subroutine run(program, arguments, text, ok, has_crashed)
        character(len=*), intent(in) :: program
        type(string_list_t), intent(in) :: arguments
        character(len=:), allocatable, intent(out) :: text
        logical, intent(out) :: ok
        logical, intent(out), optional :: has_crashed   !! did neither pass nor find anything
        character(len=:), allocatable :: error
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        job%program = program
        job%arguments = arguments
        call program_run(job, result, status, output=text, error=error)
        if (.not. status%ok()) call stop_with(status%message)
        ok = result%exit_code == 0
        if (present(has_crashed)) has_crashed = result%exit_code /= 0 .and. result%exit_code /= 1
        text = text // error
    end subroutine run

end module fo_check
