module fo_lsp
    use fo_language, only: language_check_document, message_t
    use fortstd_system, only: file_exists
    use fortsched_diag, only: diag_t, DIAG_ERROR, DIAG_WARNING
    use fortsched_lsp, only: lsp_server_t, lsp_server_init, lsp_server_run, lsp_uri_to_path
    implicit none
    private
    public :: lsp_serve

contains

    subroutine lsp_serve()
        type(lsp_server_t) :: server
        character(len=32) :: debounce
        integer :: status, value

        call lsp_server_init(server, 'fo')
        call get_environment_variable('FO_LSP_DEBOUNCE_MS', debounce, status=status)
        if (status == 0) then
            read (debounce, *, iostat=status) value
            if (status == 0) server%debounce_ms = max(0, min(60000, value))
        end if
        call lsp_server_run(server, diagnose_document)
    end subroutine lsp_serve

    subroutine diagnose_document(uri, text, diags)
        !! The document is checked with the modules it uses, as they are on disk.
        character(len=*), intent(in) :: uri, text
        type(diag_t), allocatable, intent(out) :: diags(:)
        type(message_t), allocatable :: messages(:)
        character(len=:), allocatable :: path, reason
        integer :: i

        path = trim(lsp_uri_to_path(uri))
        call language_check_document(project_of(path), path, text, messages, reason)
        allocate (diags(size(messages)))
        do i = 1, size(messages)
            associate (message => messages(i), diag => diags(i))
                diag%file = uri
                diag%line = message%line
                diag%end_line = message%line
                diag%col = utf16_column(text, message%line, message%column)
                diag%end_col = utf16_column(text, message%line, &
                    message%column + word_length(message%source, message%column))
                diag%severity = merge(DIAG_WARNING, DIAG_ERROR, message%is_advice)
                diag%message = message%reason
            end associate
        end do
    end subroutine diagnose_document

    function project_of(path) result(root)
        !! The nearest folder above with a manifest, else the one of the file.
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: root
        integer :: last

        last = index(path, '/', back=.true.)
        do while (last > 1)
            root = path(:last - 1)
            if (file_exists(root//'/fpm.toml')) return
            if (file_exists(root//'/CMakePresets.json')) return
            last = index(root, '/', back=.true.)
        end do
        root = path(:max(index(path, '/', back=.true.) - 1, 1))
    end function project_of

    pure integer function word_length(line, column) result(length)
        !! At least 1. A column that is not known gives the whole line.
        character(len=*), intent(in) :: line
        integer, intent(in) :: column

        length = len(line)
        if (column < 1 .or. column > len(line)) return
        length = verify(line(column:)//' ', 'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_') - 1
        length = max(length, 1)
    end function word_length

    integer function utf16_column(text, line, column) result(converted)
        character(len=*), intent(in) :: text
        integer, intent(in) :: line, column
        integer :: i, current_line, first, width, byte

        converted = max(1, column)
        if (line < 1 .or. column < 1) return
        first = 1
        current_line = 1
        do i = 1, len(text)
            if (current_line == line) exit
            if (text(i:i) /= achar(10)) cycle
            current_line = current_line + 1
            first = i + 1
        end do
        converted = 1
        i = first
        do while (i < first + column - 1)
            if (i > len(text)) exit
            byte = iachar(text(i:i))
            width = 1
            if (byte >= 192 .and. byte < 224) width = 2
            if (byte >= 224 .and. byte < 240) width = 3
            if (byte >= 240) width = 4
            converted = converted + 1
            if (width == 4) converted = converted + 1
            i = i + width
        end do
    end function utf16_column

end module fo_lsp
