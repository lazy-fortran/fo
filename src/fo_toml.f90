module fo_toml
    !! Reads a TOML file into a tree. Numbers, dates and true or false stay the text they are written as.
    use fortstd_string, only: string_list_t
    implicit none
    private

    integer, parameter, public :: TOML_TABLE = 1, TOML_ARRAY = 2, TOML_STRING = 3, TOML_OTHER = 4

    type :: node_t
        integer :: kind = TOML_TABLE
        integer :: first = 0, last = 0, next = 0
        character(len=:), allocatable :: key, text
    end type node_t

    type, public :: toml_t
        type(node_t), allocatable :: nodes(:)       ! 1 is the file
        integer :: n = 0
    contains
        procedure :: at => toml_at
        procedure :: text => toml_text
        procedure :: list => toml_list
        procedure :: flag => toml_flag
        procedure :: number => toml_number
        procedure :: first => toml_first
        procedure :: next => toml_next
        procedure :: key => toml_key
        procedure :: kind => toml_kind
    end type toml_t

    type :: reader_t
        character(len=:), allocatable :: s, error
        integer :: i = 1
    end type reader_t

    character, parameter :: NEW_LINE_ = achar(10), TAB = achar(9), RETURN_ = achar(13)

    public :: toml_read

contains

    subroutine toml_read(text, doc, error)
        !! `error` is empty, or says what is wrong in which line.
        character(len=*), intent(in) :: text
        type(toml_t), intent(out) :: doc
        character(len=:), allocatable, intent(out) :: error
        type(reader_t) :: r
        integer :: here, node
        logical :: is_list

        r%s = text // NEW_LINE_
        r%error = ''
        allocate (doc%nodes(64))
        doc%n = 1
        doc%nodes(1)%key = ''
        here = 1
        do
            call skip(r, .true.)
            if (r%i > len(r%s) .or. len(r%error) > 0) exit
            if (r%s(r%i:r%i) == '[') then
                r%i = r%i + 1
                is_list = r%s(r%i:r%i) == '['
                if (is_list) r%i = r%i + 1
                here = 1
                do
                    call child(r, doc, here, node)
                    if (len(r%error) > 0) exit
                    here = node
                    if (r%s(r%i:r%i) /= '.') exit
                    r%i = r%i + 1
                    here = newest(doc, here)
                end do
                if (len(r%error) > 0) exit
                call expect(r, ']')
                if (is_list) then
                    call expect(r, ']')
                    doc%nodes(here)%kind = TOML_ARRAY
                    call add(doc, here, '', node)
                    here = node
                end if
            else
                call pair(r, doc, here)
            end if
            if (len(r%error) > 0) exit
            call skip(r, .false.)
            if (r%i <= len(r%s)) then
                if (r%s(r%i:r%i) /= NEW_LINE_) call fail(r, 'end of line expected')
            end if
        end do
        error = r%error
    end subroutine toml_read

    recursive subroutine pair(r, doc, table)
        type(reader_t), intent(inout) :: r
        type(toml_t), intent(inout) :: doc
        integer, intent(in) :: table
        integer :: here, node
        here = table
        do
            call child(r, doc, here, node)
            if (len(r%error) > 0) return
            if (r%s(r%i:r%i) /= '.') exit
            r%i = r%i + 1
            here = node
        end do
        call expect(r, '=')
        call skip(r, .false.)
        call value(r, doc, node)
    end subroutine pair

    subroutine child(r, doc, parent, node)
        !! The entry of `parent` with the key that stands here, made if it is missing.
        type(reader_t), intent(inout) :: r
        type(toml_t), intent(inout) :: doc
        integer, intent(in) :: parent
        integer, intent(out) :: node
        character(len=:), allocatable :: key
        integer :: first
        node = 0
        call skip(r, .false.)
        first = r%i
        if (r%s(r%i:r%i) == '"' .or. r%s(r%i:r%i) == "'") then
            call quoted(r, key)
        else
            do while (is_bare(r%s(r%i:r%i)))
                r%i = r%i + 1
            end do
            key = r%s(first:r%i - 1)
            if (len(key) == 0) call fail(r, 'name expected')
        end if
        if (len(r%error) > 0) return
        call skip(r, .false.)
        node = find(doc, newest(doc, parent), key)
        if (node == 0) call add(doc, newest(doc, parent), key, node)
    end subroutine child

    recursive subroutine value(r, doc, node)
        type(reader_t), intent(inout) :: r
        type(toml_t), intent(inout) :: doc
        integer, intent(in) :: node
        character(len=:), allocatable :: text
        integer :: first, item
        select case (r%s(r%i:r%i))
        case ('"', "'")
            call quoted(r, text)
            doc%nodes(node)%kind = TOML_STRING
            doc%nodes(node)%text = text
        case ('[')
            doc%nodes(node)%kind = TOML_ARRAY
            r%i = r%i + 1
            do
                call skip(r, .true.)
                if (r%i > len(r%s)) call fail(r, '] expected')
                if (len(r%error) > 0) return
                if (r%s(r%i:r%i) == ']') exit
                call add(doc, node, '', item)
                call value(r, doc, item)
                if (len(r%error) > 0) return
                call skip(r, .true.)
                if (r%i > len(r%s)) cycle
                if (r%s(r%i:r%i) == ',') then
                    r%i = r%i + 1
                else if (r%s(r%i:r%i) /= ']') then
                    call fail(r, ', or ] expected')
                end if
            end do
            r%i = r%i + 1
        case ('{')
            doc%nodes(node)%kind = TOML_TABLE
            r%i = r%i + 1
            do
                call skip(r, .true.)
                if (r%i > len(r%s)) call fail(r, '} expected')
                if (len(r%error) > 0) return
                if (r%s(r%i:r%i) == '}') exit
                call pair(r, doc, node)
                if (len(r%error) > 0) return
                call skip(r, .true.)
                if (r%i > len(r%s)) cycle
                if (r%s(r%i:r%i) == ',') then
                    r%i = r%i + 1
                else if (r%s(r%i:r%i) /= '}') then
                    call fail(r, ', or } expected')
                end if
            end do
            r%i = r%i + 1
        case default
            first = r%i
            do while (index(',]}#' // NEW_LINE_ // RETURN_, r%s(r%i:r%i)) == 0)
                r%i = r%i + 1
            end do
            doc%nodes(node)%kind = TOML_OTHER
            doc%nodes(node)%text = trim(r%s(first:r%i - 1))
            if (len(doc%nodes(node)%text) == 0) call fail(r, 'value expected')
        end select
    end subroutine value

    subroutine quoted(r, text)
        type(reader_t), intent(inout) :: r
        character(len=:), allocatable, intent(out) :: text
        character :: q, c
        character(len=3) :: three
        integer :: first, last
        q = r%s(r%i:r%i)
        three = repeat(q, 3)
        first = r%i
        text = ''
        if (r%s(r%i:min(len(r%s), r%i + 2)) == three) then
            last = index(r%s(r%i + 3:), three)
            if (last == 0) then
                call fail(r, three // ' expected')
                return
            end if
            text = r%s(r%i + 3:r%i + 1 + last)
            r%i = r%i + 5 + last
            if (len(text) > 0) then
                if (text(1:1) == NEW_LINE_) text = text(2:)
            end if
            return
        end if
        r%i = r%i + 1
        do
            c = r%s(r%i:r%i)
            if (c == NEW_LINE_) then
                r%i = first
                call fail(r, q // ' expected')
                return
            end if
            if (c == q) exit
            if (c == '\' .and. q == '"') then
                r%i = r%i + 1
                select case (r%s(r%i:r%i))
                case ('n')
                    c = NEW_LINE_
                case ('t')
                    c = TAB
                case default
                    c = r%s(r%i:r%i)
                end select
            end if
            text = text // c
            r%i = r%i + 1
        end do
        r%i = r%i + 1
    end subroutine quoted

    subroutine skip(r, lines)
        !! Blanks and comments, with `lines` over several lines.
        type(reader_t), intent(inout) :: r
        logical, intent(in) :: lines
        do while (r%i <= len(r%s))
            select case (r%s(r%i:r%i))
            case (' ', TAB, RETURN_)
                r%i = r%i + 1
            case ('#')
                r%i = r%i + index(r%s(r%i:), NEW_LINE_) - 1
                if (.not. lines) return
            case (NEW_LINE_)
                if (.not. lines) return
                r%i = r%i + 1
            case default
                return
            end select
        end do
    end subroutine skip

    subroutine expect(r, c)
        type(reader_t), intent(inout) :: r
        character, intent(in) :: c
        call skip(r, .false.)
        if (r%s(r%i:r%i) /= c) then
            call fail(r, c // ' expected')
        else
            r%i = r%i + 1
        end if
    end subroutine expect

    subroutine fail(r, message)
        type(reader_t), intent(inout) :: r
        character(len=*), intent(in) :: message
        character(len=12) :: number
        integer :: k, line
        if (len(r%error) > 0) return
        line = 1
        do k = 1, min(r%i, len(r%s)) - 1
            if (r%s(k:k) == NEW_LINE_) line = line + 1
        end do
        write (number, '(i0)') line
        r%error = trim(number) // ': ' // message
    end subroutine fail

    pure logical function is_bare(c)
        character, intent(in) :: c
        is_bare = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z') .or. (c >= '0' .and. c <= '9') .or. &
            c == '-' .or. c == '_'
    end function is_bare

    subroutine add(doc, parent, key, node)
        type(toml_t), intent(inout) :: doc
        integer, intent(in) :: parent
        character(len=*), intent(in) :: key
        integer, intent(out) :: node
        type(node_t), allocatable :: grown(:)
        if (doc%n == size(doc%nodes)) then
            allocate (grown(2 * doc%n))
            grown(:doc%n) = doc%nodes
            call move_alloc(grown, doc%nodes)
        end if
        doc%n = doc%n + 1
        node = doc%n
        doc%nodes(node)%key = key
        if (doc%nodes(parent)%last > 0) then
            doc%nodes(doc%nodes(parent)%last)%next = node
        else
            doc%nodes(parent)%first = node
        end if
        doc%nodes(parent)%last = node
    end subroutine add

    pure integer function newest(doc, node)
        !! The last table of a list of tables, where later lines belong, or `node`.
        type(toml_t), intent(in) :: doc
        integer, intent(in) :: node
        newest = node
        if (doc%nodes(node)%kind == TOML_ARRAY .and. doc%nodes(node)%last > 0) newest = doc%nodes(node)%last
    end function newest

    pure integer function find(doc, node, key)
        type(toml_t), intent(in) :: doc
        integer, intent(in) :: node
        character(len=*), intent(in) :: key
        find = doc%nodes(node)%first
        do while (find > 0)
            if (doc%nodes(find)%key == key) return
            find = doc%nodes(find)%next
        end do
    end function find

    pure integer function toml_at(self, node, path) result(here)
        !! What `path`, such as "build.link", leads to from `node`, or 0.
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=*), intent(in) :: path
        integer :: first, dot
        here = node
        first = 1
        do while (first <= len(path) .and. here > 0)
            dot = index(path(first:), '.')
            if (dot == 0) dot = len(path) - first + 2
            here = find(self, here, path(first:first + dot - 2))
            first = first + dot
        end do
    end function toml_at

    subroutine toml_text(self, node, path, text)
        !! Unchanged if there is none.
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(inout) :: text
        integer :: here
        here = self%at(node, path)
        if (here == 0) return
        if (allocated(self%nodes(here)%text)) text = self%nodes(here)%text
    end subroutine toml_text

    subroutine toml_list(self, node, path, list)
        !! Appends the texts of a list, or a single text.
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=*), intent(in) :: path
        type(string_list_t), intent(inout) :: list
        integer :: here
        here = self%at(node, path)
        if (here == 0) return
        if (self%nodes(here)%kind == TOML_STRING) then
            call list%push(self%nodes(here)%text)
            return
        end if
        if (self%nodes(here)%kind /= TOML_ARRAY) return
        here = self%nodes(here)%first
        do while (here > 0)
            if (allocated(self%nodes(here)%text)) call list%push(self%nodes(here)%text)
            here = self%nodes(here)%next
        end do
    end subroutine toml_list

    logical function toml_flag(self, node, path, default) result(flag)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=*), intent(in) :: path
        logical, intent(in) :: default
        character(len=:), allocatable :: text
        text = ''
        call self%text(node, path, text)
        flag = default
        if (text == 'true') flag = .true.
        if (text == 'false') flag = .false.
    end function toml_flag

    integer function toml_number(self, node, path, default) result(number)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=*), intent(in) :: path
        integer, intent(in) :: default
        character(len=:), allocatable :: text
        integer :: status
        text = ''
        call self%text(node, path, text)
        read (text, *, iostat=status) number
        if (status /= 0) number = default
    end function toml_number

    pure integer function toml_first(self, node) result(first)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        first = 0
        if (node > 0) first = self%nodes(node)%first
    end function toml_first

    pure integer function toml_next(self, node) result(next)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        next = self%nodes(node)%next
    end function toml_next

    pure function toml_key(self, node) result(key)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        character(len=:), allocatable :: key
        key = self%nodes(node)%key
    end function toml_key

    pure integer function toml_kind(self, node) result(kind)
        class(toml_t), intent(in) :: self
        integer, intent(in) :: node
        kind = 0
        if (node > 0) kind = self%nodes(node)%kind
    end function toml_kind

end module fo_toml
