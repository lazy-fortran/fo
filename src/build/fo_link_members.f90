module fo_link_members
    !! The members of the project's library that an executable was linked from.
    !!
    !! A linker takes from an archive only the members a program needs. Its trace
    !! names them. While they, the rest of the link and the executable are
    !! unchanged, a new link would give the same executable, whatever else in the
    !! library changed. The record is a file under build/fo/link, written only
    !! by the builder that holds the project build lock. Links run in parallel,
    !! so no function here has a result of deferred length (GCC PR 113797).
    use, intrinsic :: iso_c_binding, only: c_long_long
    use fo_cache, only: HASH_LEN, hash_mod_file
    use fo_fs, only: fs_make_dir, fs_remove_file, fs_stat
    use fo_util, only: read_text_file_alloc
    use fortstd_hash, only: sha256_string
    implicit none
    private

    public :: link_members_current, link_members_names, link_members_state
    public :: link_members_record

    character(len=*), parameter :: LF = achar(10)
    character(len=*), parameter :: HEADING = 'members'

contains

    subroutine record_path(project_dir, output, path)
        character(len=*), intent(in) :: project_dir, output
        character(len=:), allocatable, intent(out) :: path
        character(len=HASH_LEN) :: name

        name = sha256_string(trim(output))
        path = trim(project_dir)//'/build/fo/link/'//name(:32)
    end subroutine record_path

    logical function link_members_current(project_dir, output, key) result(current)
        !! True when output is still what a link with this key gives. key covers
        !! everything but the content of the library members.
        character(len=*), intent(in) :: project_dir, output, key
        character(len=:), allocatable :: text, line, path, state
        character(len=HASH_LEN) :: digest
        integer :: ierr, pos

        current = .false.
        call record_path(project_dir, output, path)
        call read_text_file_alloc(path, text, ierr)
        if (ierr /= 0) return
        call file_state(output, state)
        pos = 1
        call next_line(text, pos, line)
        if (line /= trim(key)) return
        call next_line(text, pos, line)
        if (line /= state) return
        do while (pos <= len(text))
            call next_line(text, pos, line)
            if (len(line) <= HASH_LEN + 1) return
            call hash_mod_file(line(HASH_LEN + 2:), digest)
            if (digest /= line(:HASH_LEN)) return
        end do
        current = .true.
    end function link_members_current

    subroutine link_members_names(trace, archive, names)
        !! The members of archive that the linker's trace names, one per line
        !! after a heading. Blank when the trace is incomplete.
        character(len=*), intent(in) :: trace, archive
        character(len=:), allocatable, intent(out) :: names
        character(len=:), allocatable :: text, line, name
        integer :: ierr, pos
        logical :: traced

        names = ''
        call read_text_file_alloc(trace, text, ierr)
        if (ierr /= 0) return
        names = HEADING//LF
        traced = .false.
        pos = 1
        do while (pos <= len(text))
            call next_line(text, pos, line)
            ! Every trace starts with the program's own object, or on macOS with
            ! the version of the linker.
            if (index(line, trim(archive)) == 0) then
                if (index(line, '.o') > 0 .or. index(line, 'PROGRAM:ld') > 0) &
                    traced = .true.
                cycle
            end if
            call member_name(line, trim(archive), name)
            if (len(name) > 0) names = names//name(index(name, '/', back=.true.) + 1:)//LF
        end do
        if (.not. traced) names = ''
    end subroutine link_members_names

    subroutine link_members_state(names, members, record, digest)
        !! The named members with their content, as lines for the record, and a
        !! digest of names and content that is the same in every folder. Both
        !! are blank when a name fits no member or two.
        character(len=*), intent(in) :: names
        character(len=512), intent(in) :: members(:)
        character(len=:), allocatable, intent(out) :: record
        character(len=HASH_LEN), intent(out) :: digest
        character(len=:), allocatable :: line, content, lines
        character(len=HASH_LEN) :: member_digest
        integer :: pos, i, found

        record = ''
        digest = ''
        if (index(names, HEADING//LF) /= 1) return
        content = HEADING//LF
        lines = ''
        pos = len(HEADING) + 2
        do while (pos <= len(names))
            call next_line(names, pos, line)
            found = 0
            do i = 1, size(members)
                if (.not. has_name(trim(members(i)), line)) cycle
                if (found > 0) return
                found = i
            end do
            if (found == 0) return
            call hash_mod_file(members(found), member_digest)
            if (len_trim(member_digest) < HASH_LEN) return
            lines = lines//member_digest//' '//trim(members(found))//LF
            content = content//member_digest//' '//line//LF
        end do
        record = lines
        digest = sha256_string(content)
    end subroutine link_members_state

    subroutine link_members_record(project_dir, output, key, state)
        !! Keep that output was linked from the members in state.
        character(len=*), intent(in) :: project_dir, output, key, state
        character(len=:), allocatable :: path, stamp
        integer :: ierr, unit

        call record_path(project_dir, output, path)
        call fs_make_dir(trim(project_dir)//'/build/fo/link')
        call file_state(output, stamp)
        open (newunit=unit, file=path, status='replace', action='write', &
            access='stream', form='unformatted', iostat=ierr)
        if (ierr /= 0) return
        write (unit, iostat=ierr) trim(key)//LF//stamp//LF//state
        close (unit)
        if (ierr /= 0) call fs_remove_file(path)
    end subroutine link_members_record

    subroutine member_name(line, archive, name)
        !! The member in `ARCHIVE(member)` of lld, `ARCHIVE[2](member)` of Apple's
        !! linker or `(ARCHIVE)member` of GNU ld, blank in a line for the archive
        !! itself.
        character(len=*), intent(in) :: line, archive
        character(len=:), allocatable, intent(out) :: name
        integer :: after, open

        name = ''
        after = index(line, archive) + len(archive)
        if (after > len(line)) return
        if (line(after:after) == ')') then
            name = line(after + 1:)
        else if (line(len(line):) == ')') then
            open = index(line(after:), '(', back=.true.)
            if (open > 0) name = line(after + open:len(line) - 1)
        end if
    end subroutine member_name

    pure logical function has_name(path, name)
        character(len=*), intent(in) :: path, name

        has_name = path(index(path, '/', back=.true.) + 1:) == name
    end function has_name

    subroutine file_state(path, state)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: state
        character(len=48) :: text
        integer(c_long_long) :: mtime, size
        logical :: ok

        call fs_stat(trim(path), mtime, size, ok)
        state = 'missing'
        if (.not. ok) return
        write (text, '(i0,1x,i0)') mtime, size
        state = trim(text)
    end subroutine file_state

    subroutine next_line(text, pos, line)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos
        character(len=:), allocatable, intent(out) :: line
        integer :: n

        n = index(text(pos:), LF)
        if (n == 0) n = len(text) - pos + 2
        line = text(pos:pos + n - 2)
        pos = pos + n
    end subroutine next_line

end module fo_link_members
