module fo_test
    !! The tests of a project with fpm.toml: which programs, which cases, and
    !! what each depends on.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_build, only: build_hash_of, build_link_of, build_t, OUT
    use fo_cases, only: case_t
    use fo_files, only: files_hash, is_source, list_tree
    use fo_project, only: IS_APP, IS_TEST, target_t
    use fo_store, only: product_t, store_find, store_note
    use fo_text, only: LINE, matches
    use fortstd_hash, only: sha256_string
    use fortstd_map, only: str_map_t
    use fortstd_program, only: environment_copy, environment_set, job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: string_list_t, split
    use fortstd_system, only: file_read_all, folder_exists
    implicit none
    private

    public :: tests_choose, tests_list, is_slow, tests_reads

contains

    logical function is_slow(b, t)
        type(build_t), intent(in) :: b
        type(target_t), intent(in) :: t
        integer :: k
        is_slow = index(t%name, '_slow', back=.true.) == len(t%name) - 4 .and. len(t%name) > 5
        do k = 1, b%packages(1)%slow%n
            if (is_meant(t, b%packages(1)%slow%items(k)%s)) is_slow = .true.
        end do
    end function is_slow

    logical function is_meant(t, pattern)
        !! A pattern for the name, or for the path of the main file.
        type(target_t), intent(in) :: t
        character(len=*), intent(in) :: pattern
        is_meant = matches(t%name, pattern) .or. matches(t%main, pattern) .or. matches(t%main, pattern // '.f90')
    end function is_meant

    subroutine tests_choose(b, patterns, with_slow, names, unknown)
        !! Names of the programs to build. A test that is named runs even if it is slow.
        type(build_t), intent(in) :: b
        type(string_list_t), intent(in) :: patterns
        logical, intent(in) :: with_slow
        type(string_list_t), intent(out) :: names, unknown
        character(len=:), allocatable :: pattern
        logical :: found
        integer :: k, i, colon
        if (patterns%n == 0) then
            do k = 1, size(b%targets)
                if (b%targets(k)%kind /= IS_TEST) cycle
                if (with_slow .or. .not. is_slow(b, b%targets(k))) call names%push(b%targets(k)%name)
            end do
            return
        end if
        do i = 1, patterns%n
            pattern = patterns%items(i)%s
            colon = index(pattern, '::')
            if (colon > 0) pattern = pattern(:colon - 1)
            found = .false.
            do k = 1, size(b%targets)
                if (b%targets(k)%kind /= IS_TEST) cycle
                if (.not. is_meant(b%targets(k), pattern)) cycle
                found = .true.
                if (.not. names%has(b%targets(k)%name)) call names%push(b%targets(k)%name)
            end do
            if (.not. found) call unknown%push(patterns%items(i)%s)
        end do
    end subroutine tests_choose

    subroutine tests_reads(b, files, programs)
        !! What stands in the files that the project names and in its programs.
        type(build_t), intent(inout) :: b
        character(len=:), allocatable, intent(out) :: files, programs
        integer :: k
        call hash_inputs(b, b%packages(1)%inputs, files, all_if_none=.true.)
        programs = ''
        do k = 1, size(b%targets)
            if (b%targets(k)%kind == IS_APP) programs = programs // build_hash_of(b, build_link_of(b, k)) // LINE
        end do
    end subroutine tests_reads

    subroutine tests_list(b, names, patterns, cases)
        !! The cases of the built programs with their keys.
        type(build_t), intent(inout) :: b
        type(string_list_t), intent(in) :: names, patterns
        type(case_t), allocatable, intent(out) :: cases(:)
        type(case_t), allocatable :: grown(:)
        type(string_list_t) :: listed, files
        character(len=:), allocatable :: common, apps, hash, text, name, extra
        logical :: starts
        integer :: k, i, a, n, tab
        character(len=64) :: hex

        allocate (cases(64))
        n = 0
        call tests_reads(b, common, apps)
        do k = 1, size(b%targets)
            if (b%targets(k)%kind /= IS_TEST) cycle
            if (.not. names%has(b%targets(k)%name)) cycle
            a = build_link_of(b, k)
            hash = build_hash_of(b, a)
            if (len(hash) == 0) cycle
            extra = ''
            do i = 1, size(b%packages(1)%groups)
                if (.not. any_meant(b%targets(k), b%packages(1)%groups(i)%tests)) cycle
                call hash_inputs(b, b%packages(1)%groups(i)%paths, text, all_if_none=.false.)
                extra = extra // text
            end do
            call learn(b%actions(a)%output, hash, common // extra, starts, listed)
            if (starts) extra = extra // apps
            do i = 1, max(1, listed%n)
                name = ''
                text = common
                if (listed%n > 0) then
                    name = listed%items(i)%s
                    tab = index(name, achar(9))
                    if (tab > 0) then
                        ! a case that names its files depends on no others
                        files = split(name(tab + 1:), ';')
                        name = name(:tab - 1)
                        call hash_inputs(b, files, text, all_if_none=.false.)
                    end if
                    if (.not. is_chosen(b%targets(k), name, patterns)) cycle
                end if
                if (n == size(cases)) then
                    allocate (grown(2*n))
                    grown(:n) = cases
                    call move_alloc(grown, cases)
                end if
                n = n + 1
                associate (c => cases(n))
                    c%name = b%targets(k)%name
                    if (len(name) > 0) c%name = c%name // '::' // name
                    c%job%program = b%actions(a)%output
                    c%job%arguments = b%targets(k)%arguments
                    if (len(name) > 0) then
                        allocate (c%job%environment)
                        call c%job%environment%push('FO_TEST_CASE=' // name)
                    end if
                    c%limit = merge(b%packages(1)%slow_limit, b%packages(1)%limit, is_slow(b, b%targets(k)))
                    hex = sha256_string('test 1' // LINE // hash // LINE // name // LINE // &
                        b%targets(k)%arguments%join(LINE) // LINE // text // extra)
                    c%key = hex
                end associate
            end do
        end do
        cases = cases(:n)
    end subroutine tests_list

    logical function any_meant(t, patterns)
        type(target_t), intent(in) :: t
        type(string_list_t), intent(in) :: patterns
        integer :: k
        any_meant = .true.
        do k = 1, patterns%n
            if (is_meant(t, patterns%items(k)%s)) return
        end do
        any_meant = .false.
    end function any_meant

    logical function is_chosen(t, name, patterns)
        !! Whether a pattern PROGRAM or PROGRAM::CASE stands for the case.
        type(target_t), intent(in) :: t
        character(len=*), intent(in) :: name
        type(string_list_t), intent(in) :: patterns
        integer :: k, colon
        is_chosen = .true.
        if (patterns%n == 0) return
        do k = 1, patterns%n
            colon = index(patterns%items(k)%s, '::')
            if (colon == 0) then
                if (is_meant(t, patterns%items(k)%s)) return
            else if (is_meant(t, patterns%items(k)%s(:colon - 1))) then
                if (matches(name, patterns%items(k)%s(colon + 2:))) return
            end if
        end do
        is_chosen = .false.
    end function is_chosen

    subroutine learn(path, hash, inputs, starts, listed)
        !! Whether the program can start others, asked once for each content, and
        !! its cases, asked again when its inputs change, since it may find them there.
        character(len=*), intent(in) :: path, hash, inputs
        logical, intent(out) :: starts
        type(string_list_t), intent(out) :: listed
        character(len=*), parameter :: STARTERS(7) = [character(len=24) :: 'execute_command_line', 'posix_spawn', 'execve', &
            'execvp', 'popen', 'system@GLIBC', '_system']
        type(product_t), allocatable :: products(:)
        type(string_list_t) :: lines
        type(job_t) :: job
        type(program_result_t) :: result
        type(status_t) :: status
        character(len=:), allocatable :: note, text, output
        character(len=64) :: hex
        logical :: found
        integer :: k
        hex = sha256_string('about 2 ' // hash)
        call store_find(hex, products, note, found)
        if (.not. found) then
            call file_read_all(path, text, status)
            note = '-'
            do k = 1, size(STARTERS)
                if (contains_text(text, trim(STARTERS(k)))) note = 's'
            end do
            if (contains_text(text, 'FO_TEST_LIST')) note = note // 'l'
            call store_note(hex, note)
        end if
        starts = note(1:1) == 's'
        if (len(note) < 2) return
        hex = sha256_string('cases 1 ' // hash // LINE // inputs)
        call store_find(hex, products, note, found)
        if (.not. found) then
            job%program = path
            allocate (job%environment)
            call environment_copy(job%environment)
            call environment_set(job%environment, 'FO_TEST_LIST', '1')
            call program_run(job, result, status, output=output, limit=60000000000_int64)
            if (.not. status%ok() .or. result%exit_code /= 0) return
            note = ''
            lines = split(output, LINE)
            do k = 1, lines%n
                if (index(lines%items(k)%s, 'fo-case ') == 1) note = note // lines%items(k)%s(9:) // LINE
            end do
            call store_note(hex, note)
        end if
        lines = split(note, LINE)
        do k = 1, lines%n
            if (len_trim(lines%items(k)%s) > 0) call listed%push(lines%items(k)%s)
        end do
    end subroutine learn

    pure logical function contains_text(text, part)
        !! `index` of gfortran compares at every place. Most places differ in
        !! the first two bytes.
        character(len=*), intent(in) :: text, part
        integer :: k
        contains_text = .true.
        do k = 1, len(text) - len(part) + 1
            if (text(k:k) /= part(1:1)) cycle
            if (text(k + 1:k + 1) /= part(2:2)) cycle
            if (text(k:k + len(part) - 1) == part) return
        end do
        contains_text = .false.
    end function contains_text

    subroutine hash_inputs(b, paths, text, all_if_none)
        !! Names and hashes of the files. If the project declares none, all its
        !! files count but those that are compiled and texts for readers, so
        !! that a forgotten one costs time and never hides a failure.
        type(build_t), intent(inout) :: b
        type(string_list_t), intent(in) :: paths
        character(len=:), allocatable, intent(out) :: text
        logical, intent(in) :: all_if_none
        type(string_list_t) :: found
        type(str_map_t) :: compiled
        integer, allocatable :: which(:)
        integer :: k, n, i
        character(len=64) :: hex
        if (paths%n == 0 .and. all_if_none) then
            call list_tree('', found)
            do k = 1, b%n_actions
                if (b%actions(k)%file > 0) call compiled%set(b%files%at(b%actions(k)%file)%path, 1_int64)
            end do
            n = 0
            do k = 1, found%n
                associate (path => found%items(k)%s)
                    if (compiled%has(path)) cycle
                    if (index(path, 'test') /= 1) then
                        if (index(path, 'src/') == 1 .and. is_source(path)) cycle
                        if (index(path, '.md', back=.true.) == max(1, len(path) - 2)) cycle
                        if (path == 'LICENSE') cycle
                    end if
                end associate
                n = n + 1
                if (n < k) found%items(n)%s = found%items(k)%s
            end do
            found%n = n
        else
            do k = 1, paths%n
                if (folder_exists(paths%items(k)%s)) then
                    call list_tree(paths%items(k)%s, found)
                else
                    call found%push(paths%items(k)%s)
                end if
            end do
        end if
        call found%sort()
        allocate (which(found%n))
        do k = 1, found%n
            call b%files%look(found%items(k)%s, which(k))
            if (b%files%at(which(k))%is_there .and. len(b%files%at(which(k))%hash) == 0) b%is_changed = .true.
        end do
        call files_hash(b%files, which)
        n = 0
        do i = 1, 2
            if (i == 2) allocate (character(len=n) :: text)
            n = 0
            do k = 1, found%n
                associate (f => b%files%at(which(k)))
                    if (i == 2) text(n + 1:n + len(f%path) + len(f%hash) + 2) = f%path // ' ' // f%hash // LINE
                    n = n + len(f%path) + len(f%hash) + 2
                end associate
            end do
        end do
        hex = sha256_string(text)
        text = hex // LINE
    end subroutine hash_inputs

end module fo_test
