module fo_doc
    !! The site of a project: its examples write figures and texts, then the
    !! program fdoc makes the pages. fdoc reads [extra.fdoc] of fpm.toml or ford.md.
    use fo_check, only: tool
    use fo_text, only: base_name, joined, LINE, say, stop_with, words
    use fo_toml, only: toml_read, toml_t
    use fortstd_program, only: job_t, program_result_t, program_run
    use fortstd_status, only: status_t
    use fortstd_string, only: split, string_list_t
    use fortstd_system, only: file_copy, file_exists, file_read_all, file_write_all, folder_close, folder_create, folder_open, &
        folder_remove_tree, name_resolve
    implicit none
    private
    character(len=*), parameter :: MEDIA = 'build/doc-media'

    public :: doc_examples, doc_make

contains

    subroutine doc_examples(examples)
        !! From [extra.fo.doc] of fpm.toml or the line fo_doc_examples of ford.md.
        type(string_list_t), intent(out) :: examples
        character(len=*), parameter :: KEY = 'fo_doc_examples:'
        type(string_list_t) :: lines
        type(toml_t) :: t
        type(status_t) :: status
        character(len=:), allocatable :: text, error
        integer :: k
        call file_read_all('fpm.toml', text, status)
        if (status%ok()) then
            call toml_read(text, t, error)
            if (len(error) > 0) call stop_with('fpm.toml:' // error)
            call t%list(1, 'extra.fo.doc.examples', examples)
            return
        end if
        call file_read_all('ford.md', text, status)
        if (.not. status%ok()) call stop_with('there is no fpm.toml and no ford.md')
        lines = split(text, LINE)
        do k = 1, lines%n
            if (index(lines%items(k)%s, KEY) == 1) call words(lines%items(k)%s(len(KEY) + 1:), examples)
        end do
    end subroutine doc_examples

    subroutine doc_make(programs)
        !! Each program runs in a new folder. What it prints is there as NAME.txt.
        type(string_list_t), intent(in) :: programs
        type(job_t) :: job, empty
        type(program_result_t) :: result
        type(status_t) :: status
        type(toml_t) :: t
        character(len=:), allocatable :: path, output, error, text, own_media, own_output, place, project
        integer :: k
        own_media = ''
        own_output = ''
        project = 'ford.md'
        call file_read_all('fpm.toml', text, status)
        if (status%ok()) then
            call toml_read(text, t, error)
            if (t%at(1, 'extra.fdoc') > 0 .or. .not. file_exists('ford.md')) project = 'fpm.toml'
            call t%text(1, 'extra.fdoc.media_dir', own_media)
            call t%text(1, 'extra.fdoc.output_dir', own_output)
        end if
        call folder_remove_tree(MEDIA, status)
        call folder_create(MEDIA, status, parents=.true.)
        call name_resolve(MEDIA, place, status)
        if (.not. status%ok()) call stop_with(status%message)
        do k = 1, programs%n
            job = empty
            call name_resolve(programs%items(k)%s, path, status)
            if (.not. status%ok()) call stop_with(status%message)
            job%program = path
            call folder_open(job%folder, place, status)
            call program_run(job, result, status, output=output, error=error)
            if (.not. status%ok()) call stop_with(status%message)
            if (result%exit_code /= 0) call stop_with(base_name(path) // ' failed' // LINE // output // error, 1)
            call folder_close(job%folder, status)
            call file_write_all(joined(MEDIA, base_name(path) // '.txt'), output // error, status)
        end do
        if (len(own_media) > 0) call add_media(joined('', own_media))
        call tool('fdoc', path)
        job = empty
        job%program = path
        call job%arguments%push(project)
        if (project == 'fpm.toml' .and. len(own_output) == 0) then
            own_output = 'build/doc'
            call job%arguments%push('-o')
            call job%arguments%push(own_output)
        end if
        call job%arguments%push('--config')
        call job%arguments%push('media_dir = "' // place // '"')
        call program_run(job, result, status)
        if (.not. status%ok()) call stop_with(status%message)
        if (result%exit_code /= 0) call stop_with('fdoc failed', 1)
        if (len(own_output) > 0) call say(joined(own_output, 'index.html'))
    end subroutine doc_make

    subroutine add_media(folder)
        !! Figures of the project that no example writes.
        use fo_files, only: list_tree
        use fo_text, only: folder_of
        character(len=*), intent(in) :: folder
        type(string_list_t) :: files
        type(status_t) :: status
        character(len=:), allocatable :: to
        integer :: k
        if (folder == MEDIA) return
        call list_tree(folder, files)
        do k = 1, files%n
            to = joined(MEDIA, files%items(k)%s(len(folder) + 2:))
            call folder_create(folder_of(to), status, parents=.true.)
            call file_copy(files%items(k)%s, to, status)
            if (.not. status%ok()) call stop_with(status%message)
        end do
    end subroutine add_media

end module fo_doc
