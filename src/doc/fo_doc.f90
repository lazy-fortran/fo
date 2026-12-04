module fo_doc
    !! `fo doc`: run the documentation examples, then fdoc.
    !!
    !! Settings come from fdoc's own `[extra.fdoc]` (or `[extra.ford]`) table in
    !! fpm.toml, else from the `ford.md` project file. fo reads only the keys it
    !! must know: `output_dir` and `media_dir`, plus its example list from
    !! `[extra.fo.doc] examples` or the `fo_doc_examples:` line of ford.md.
    use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
    use fo_cache, only: cache_root
    use fo_fs, only: fs_find_executable, fs_make_dir, fs_remove_tree, fs_rename, &
        fs_collect_files, fs_copy_mode
    use fo_process, only: process_run_argv_logged, argv_push, process_self_executable, &
        process_exit, process_getpid, process_getcwd
    use fo_util, only: make_tmpfile, delete_tmpfile, read_text_file_alloc
    implicit none
    private

    public :: doc_cli, doc_config_t, doc_config_read, doc_print_usage
    public :: FDOC_URL, FDOC_COMMIT

    character(len=*), parameter :: FDOC_URL = 'https://github.com/lazy-fortran/fdoc.git'
    character(len=*), parameter :: FDOC_COMMIT = '60a00eef9c01ef88b1f48d7c2e12be7c9b606066'
    character(len=*), parameter :: MEDIA_DIR = 'build/doc-media'
    character(len=*), parameter :: OUTPUT_DIR = 'build/doc'
    integer, parameter :: MAX_EXAMPLES = 128

    type :: doc_config_t
        character(len=:), allocatable :: project_file !! fpm.toml or ford.md
        character(len=:), allocatable :: output_dir !! '' unless the project sets it
        character(len=:), allocatable :: media_dir !! static media, '' if none
        character(len=256) :: examples(MAX_EXAMPLES) = ''
        integer :: n_examples = 0
    end type doc_config_t

contains

    subroutine doc_cli()
        type(doc_config_t) :: config
        character(len=4096) :: arg, fdoc, cwd
        character(len=:), allocatable :: error, media, packed
        logical :: run_examples
        integer :: i, n_args, exitcode

        run_examples = .true.
        do i = 2, command_argument_count()
            call get_command_argument(i, arg)
            select case (trim(arg))
            case ('--no-examples')
                run_examples = .false.
            case ('-h', '--help')
                call doc_print_usage(output_unit)
                return
            case default
                write (error_unit, '(a)') 'fo doc: unknown option: '//trim(arg)
                call doc_print_usage(error_unit)
                call process_exit(2)
            end select
        end do

        call doc_config_read('.', config, error)
        if (len(error) > 0) call fail(error)
        call process_getcwd(cwd, exitcode)
        if (exitcode /= 0) call fail('cannot read the working directory')
        media = trim(cwd)//'/'//MEDIA_DIR

        ! A fresh directory, so a figure an example no longer writes disappears.
        call fs_remove_tree(media)
        call fs_make_dir(media, exitcode)
        if (exitcode /= 0) call fail('cannot create '//MEDIA_DIR)
        if (len(config%media_dir) > 0) call copy_media(config%media_dir, media)

        if (run_examples .and. config%n_examples > 0) then
            ! Build first, so each <name>.txt holds the program's output only.
            call run_self([character(len=8) :: 'build'], '')
            do i = 1, config%n_examples
                call run_example(trim(config%examples(i)), media)
            end do
        end if

        call doc_resolve_fdoc(fdoc, error)
        if (len(error) > 0) call fail(error)
        packed = ''
        n_args = 0
        call argv_push(packed, n_args, trim(fdoc))
        call argv_push(packed, n_args, config%project_file)
        if (len(config%output_dir) == 0) then
            call argv_push(packed, n_args, '-o')
            call argv_push(packed, n_args, OUTPUT_DIR)
        end if
        call argv_push(packed, n_args, '--config')
        call argv_push(packed, n_args, 'media_dir = "'//media//'"')
        call process_run_argv_logged('.', packed, n_args, '', .false., 0, exitcode)
        if (exitcode /= 0) call fail('fdoc failed')
        if (len(config%output_dir) == 0) then
            write (output_unit, '(a)') 'fo doc: '//OUTPUT_DIR//'/index.html'
        else
            write (output_unit, '(a)') 'fo doc: '//config%output_dir//'/index.html'
        end if
    end subroutine doc_cli

    subroutine doc_print_usage(unit)
        integer, intent(in) :: unit

        write (unit, '(a)') 'usage: fo doc [--no-examples]'
        write (unit, '(a)') ''
        write (unit, '(a)') 'Run the [extra.fo.doc] examples in '//MEDIA_DIR// &
            ', then fdoc with media_dir there.'
        write (unit, '(a)') 'Settings: [extra.fdoc] in fpm.toml, else ford.md '// &
            '(examples: fo_doc_examples: a b).'
        write (unit, '(a)') 'Output: '//OUTPUT_DIR//' unless output_dir is set.'
        write (unit, '(a)') '  --no-examples  skip running the examples'
        write (unit, '(a)') 'fdoc: from PATH, else '//FDOC_URL//' at '//FDOC_COMMIT
    end subroutine doc_print_usage

    subroutine fail(message)
        character(len=*), intent(in) :: message

        write (error_unit, '(a)') 'fo doc: '//message
        call process_exit(1)
    end subroutine fail

    subroutine doc_config_read(project_dir, config, error)
        !! Same precedence as fdoc: an [extra.fdoc]/[extra.ford] table wins over ford.md.
        character(len=*), intent(in) :: project_dir
        type(doc_config_t), intent(out) :: config
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: text
        logical :: exists, found
        integer :: status

        error = ''
        config%project_file = ''
        config%output_dir = ''
        config%media_dir = ''
        found = .false.
        inquire (file=project_dir//'/fpm.toml', exist=exists)
        if (exists) then
            call read_text_file_alloc(project_dir//'/fpm.toml', text, status)
            if (status /= 0) then
                error = 'cannot read fpm.toml'
                return
            end if
            call parse_manifest(text, config, found, error)
            if (len(error) > 0) return
        end if
        if (found) then
            config%project_file = 'fpm.toml'
            return
        end if
        inquire (file=project_dir//'/ford.md', exist=exists)
        if (.not. exists) then
            error = 'no [extra.fdoc] table in fpm.toml and no ford.md'
            return
        end if
        call read_text_file_alloc(project_dir//'/ford.md', text, status)
        if (status /= 0) then
            error = 'cannot read ford.md'
            return
        end if
        config%project_file = 'ford.md'
        call parse_ford(text, config, error)
    end subroutine doc_config_read

    subroutine parse_manifest(text, config, found, error)
        character(len=*), intent(in) :: text
        type(doc_config_t), intent(inout) :: config
        logical, intent(out) :: found
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: line, section, key, val, accum
        integer :: start, finish, eq
        logical :: in_array

        found = .false.
        section = ''
        accum = ''
        in_array = .false.
        start = 1
        do while (start <= len(text))
            finish = index(text(start:), new_line('a'))
            if (finish == 0) then
                finish = len(text) + 1
            else
                finish = start + finish - 1
            end if
            line = trim(adjustl(strip_comment(text(start:finish - 1))))
            start = finish + 1
            if (len(line) == 0) cycle
            if (in_array) then
                accum = accum//' '//line
                if (index(line, ']') == 0) cycle
                in_array = .false.
                call add_examples(accum, config, error)
                if (len(error) > 0) return
                cycle
            end if
            if (line(1:1) == '[') then
                section = header_name(line)
                if (section == 'extra.fdoc' .or. section == 'extra.ford') found = .true.
                cycle
            end if
            eq = index(line, '=')
            if (eq < 2) cycle
            key = trim(line(:eq - 1))
            val = trim(adjustl(line(eq + 1:)))
            select case (section)
            case ('extra.fdoc', 'extra.ford')
                if (key == 'output_dir') config%output_dir = unquote(val)
                if (key == 'media_dir') config%media_dir = unquote(val)
            case ('extra.fo.doc')
                if (key /= 'examples') then
                    error = 'unknown key in [extra.fo.doc]: '//key
                    return
                end if
                if (index(val, ']') == 0) then
                    in_array = .true.
                    accum = val
                    cycle
                end if
                call add_examples(val, config, error)
                if (len(error) > 0) return
            end select
        end do
        if (in_array) error = 'unterminated examples array in [extra.fo.doc]'
    end subroutine parse_manifest

    subroutine add_examples(array, config, error)
        !! Every double-quoted string of a TOML string array, in order.
        character(len=*), intent(in) :: array
        type(doc_config_t), intent(inout) :: config
        character(len=:), allocatable, intent(inout) :: error
        integer :: i, close_quote

        i = 1
        do while (i <= len(array))
            if (array(i:i) /= '"') then
                i = i + 1
                cycle
            end if
            close_quote = index(array(i + 1:), '"')
            if (close_quote == 0) then
                error = 'unterminated string in [extra.fo.doc] examples'
                return
            end if
            call push_example(array(i + 1:i + close_quote - 1), config, error)
            if (len(error) > 0) return
            i = i + close_quote + 1
        end do
    end subroutine add_examples

    subroutine parse_ford(text, config, error)
        !! FORD metadata: `key: value` lines up to the first blank line, where a
        !! more indented line continues the previous key.
        character(len=*), intent(in) :: text
        type(doc_config_t), intent(inout) :: config
        character(len=:), allocatable, intent(inout) :: error
        character(len=:), allocatable :: raw, key, val
        integer :: start, finish, colon

        key = ''
        start = 1
        do while (start <= len(text))
            finish = index(text(start:), new_line('a'))
            if (finish == 0) then
                finish = len(text) + 1
            else
                finish = start + finish - 1
            end if
            raw = text(start:finish - 1)
            start = finish + 1
            if (len_trim(raw) == 0) exit
            if (raw(1:1) == ' ' .or. raw(1:1) == achar(9)) then
                val = trim(adjustl(raw))
            else
                colon = index(raw, ':')
                if (colon < 2) exit
                key = trim(adjustl(raw(:colon - 1)))
                val = trim(adjustl(raw(colon + 1:)))
            end if
            select case (key)
            case ('output_dir')
                config%output_dir = val
            case ('media_dir')
                config%media_dir = val
            case ('fo_doc_examples')
                call add_words(val, config, error)
                if (len(error) > 0) return
            end select
        end do
    end subroutine parse_ford

    subroutine add_words(list, config, error)
        character(len=*), intent(in) :: list
        type(doc_config_t), intent(inout) :: config
        character(len=:), allocatable, intent(inout) :: error
        integer :: i, first

        i = 1
        do while (i <= len(list))
            if (is_separator(list(i:i))) then
                i = i + 1
                cycle
            end if
            first = i
            do while (i <= len(list))
                if (is_separator(list(i:i))) exit
                i = i + 1
            end do
            call push_example(list(first:i - 1), config, error)
            if (len(error) > 0) return
        end do
    end subroutine add_words

    pure logical function is_separator(c)
        character, intent(in) :: c

        is_separator = c == ' ' .or. c == ',' .or. c == achar(9)
    end function is_separator

    subroutine push_example(name, config, error)
        character(len=*), intent(in) :: name
        type(doc_config_t), intent(inout) :: config
        character(len=:), allocatable, intent(inout) :: error

        if (len_trim(name) == 0 .or. len_trim(name) > len(config%examples(1))) then
            error = 'invalid example name: "'//name//'"'
            return
        end if
        if (config%n_examples >= MAX_EXAMPLES) then
            error = 'too many examples'
            return
        end if
        config%n_examples = config%n_examples + 1
        config%examples(config%n_examples) = name
    end subroutine push_example

    function strip_comment(line) result(stripped)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: stripped
        logical :: quoted
        integer :: i

        quoted = .false.
        do i = 1, len(line)
            if (line(i:i) == '"') quoted = .not. quoted
            if (line(i:i) == '#' .and. .not. quoted) then
                stripped = line(:i - 1)
                return
            end if
        end do
        stripped = line
    end function strip_comment

    function header_name(line) result(name)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: name
        integer :: last

        last = index(line, ']') - 1
        name = ''
        if (last < 2) return
        name = trim(adjustl(line(2:last)))
        if (len(name) > 0) then
            if (name(1:1) == '[') name = trim(adjustl(name(2:)))
        end if
    end function header_name

    function unquote(value) result(text)
        character(len=*), intent(in) :: value
        character(len=:), allocatable :: text
        integer :: n

        text = trim(value)
        n = len(text)
        if (n >= 2) then
            if ((text(1:1) == '"' .and. text(n:n) == '"') .or. &
                (text(1:1) == "'" .and. text(n:n) == "'")) text = text(2:n - 1)
        end if
    end function unquote

    subroutine run_example(name, media)
        !! Through `fo exec`, so fpm examples, apps and CMake targets all resolve
        !! as they do on the command line. Its output goes to <media>/<name>.txt.
        character(len=*), intent(in) :: name, media
        character(len=:), allocatable :: output
        integer :: status

        write (output_unit, '(a)') 'fo doc: example '//name
        call run_self([character(len=4096) :: 'exec', '--no-build', '--cwd', &
            media, name], media//'/'//name//'.txt', status)
        call read_text_file_alloc(media//'/'//name//'.txt', output, status)
        if (status == 0) write (output_unit, '(a)', advance='no') output
        if (status /= 0) call fail('example '//name//' wrote no output file')
    end subroutine run_example

    subroutine run_self(words, log_file, status)
        !! Run this fo with words; a nonzero exit fails fo doc.
        character(len=*), intent(in) :: words(:), log_file
        integer, intent(out), optional :: status
        character(len=4096) :: self
        character(len=:), allocatable :: packed, output
        integer :: n_args, exitcode, i, read_status
        logical :: found

        call process_self_executable(self, found)
        if (.not. found) call fail('cannot locate the running fo executable')
        packed = ''
        n_args = 0
        call argv_push(packed, n_args, trim(self))
        do i = 1, size(words)
            call argv_push(packed, n_args, trim(words(i)))
        end do
        call process_run_argv_logged('.', packed, n_args, log_file, .false., 0, exitcode)
        if (present(status)) status = exitcode
        if (exitcode == 0) return
        if (len(log_file) > 0) then
            call read_text_file_alloc(log_file, output, read_status)
            if (read_status == 0) write (error_unit, '(a)', advance='no') output
        end if
        call fail('fo '//trim(words(1))//' failed for '//trim(words(size(words))))
    end subroutine run_self

    subroutine copy_media(source, media)
        !! The project's static media_dir joins the generated files.
        character(len=*), intent(in) :: source, media
        character(len=4096), allocatable :: files(:)
        character(len=:), allocatable :: root, relative
        integer :: n_files, i, status, slash

        root = source
        if (len(root) > 2) then
            if (root(1:2) == './') root = root(3:)
        end if
        allocate (files(8192))
        call fs_collect_files(root, '', '', '', files, n_files, ierr=status)
        if (status /= 0) call fail('cannot list media_dir '//source)
        do i = 1, n_files
            relative = trim(files(i))
            if (index(relative, root//'/') == 1) relative = relative(len(root) + 2:)
            slash = index(relative, '/', back=.true.)
            if (slash > 0) call fs_make_dir(media//'/'//relative(:slash - 1))
            if (fs_copy_mode(trim(files(i)), media//'/'//relative) /= 0) &
                call fail('cannot copy '//trim(files(i)))
        end do
    end subroutine copy_media

    subroutine doc_resolve_fdoc(path, error)
        !! PATH first; else the pinned fork, built once per commit in fo's cache.
        character(len=*), intent(out) :: path
        character(len=:), allocatable, intent(out) :: error
        character(len=4096) :: root, self
        character(len=:), allocatable :: tools, final, stage, packed, log_text
        character(len=512) :: log_file
        character(len=32) :: suffix
        integer :: n_args, exitcode, status
        logical :: found

        error = ''
        call fs_find_executable('fdoc', path, found)
        if (found) return
        call cache_root(root)
        tools = trim(root)//'/tools/fdoc'
        final = tools//'/'//FDOC_COMMIT
        path = final//'/bin/fdoc'
        inquire (file=trim(path), exist=found)
        if (found) return

        call process_self_executable(self, found)
        if (.not. found) then
            error = 'cannot locate the running fo executable'
            return
        end if
        write (error_unit, '(a)') 'fo doc: building fdoc '//FDOC_COMMIT(1:12)// &
            ' into '//final
        write (suffix, '(a,i0)') '.tmp-', process_getpid()
        stage = final//trim(suffix)
        call fs_remove_tree(stage)
        call fs_make_dir(tools)
        call make_tmpfile('fo-doc-fdoc', log_file)

        packed = ''
        n_args = 0
        call argv_push(packed, n_args, 'git')
        call argv_push(packed, n_args, 'clone')
        call argv_push(packed, n_args, '--no-checkout')
        call argv_push(packed, n_args, '--')
        call argv_push(packed, n_args, FDOC_URL)
        call argv_push(packed, n_args, stage//'/src')
        call process_run_argv_logged('', packed, n_args, trim(log_file), .false., &
            300, exitcode)
        if (exitcode == 0) then
            packed = ''
            n_args = 0
            call argv_push(packed, n_args, 'git')
            call argv_push(packed, n_args, '-C')
            call argv_push(packed, n_args, stage//'/src')
            call argv_push(packed, n_args, 'checkout')
            call argv_push(packed, n_args, '--detach')
            call argv_push(packed, n_args, FDOC_COMMIT)
            call process_run_argv_logged('', packed, n_args, trim(log_file), .true., &
                60, exitcode)
        end if
        if (exitcode == 0) then
            packed = ''
            n_args = 0
            call argv_push(packed, n_args, trim(self))
            call argv_push(packed, n_args, 'install')
            call argv_push(packed, n_args, '--prefix')
            call argv_push(packed, n_args, stage)
            call process_run_argv_logged(stage//'/src', packed, n_args, trim(log_file), &
                .true., 3600, exitcode)
        end if
        if (exitcode == 0) then
            inquire (file=stage//'/bin/fdoc', exist=found)
            if (.not. found) exitcode = 1
        end if
        if (exitcode /= 0) then
            call read_text_file_alloc(trim(log_file), log_text, status)
            if (status /= 0) log_text = ''
            error = 'cannot build fdoc '//FDOC_COMMIT//new_line('a')//log_text
            call delete_tmpfile(trim(log_file))
            call fs_remove_tree(stage)
            return
        end if
        call delete_tmpfile(trim(log_file))
        call fs_remove_tree(stage//'/src')
        ! A concurrent fo doc may have published the same commit first.
        if (fs_rename(stage, final) /= 0) call fs_remove_tree(stage)
        inquire (file=trim(path), exist=found)
        if (.not. found) error = 'cannot publish fdoc at '//final
    end subroutine doc_resolve_fdoc

end module fo_doc
