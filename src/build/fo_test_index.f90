module fo_test_index
    !! The per-project record of the last test run: for each case its last
    !! status, its cost (CPU time, peak memory, bytes written) and, for a
    !! PASS, the input closure digest the PASS was observed
    !! at and the key of the programs that gave it (the reuse keys of
    !! `fo test`, see fo_test_cache). One small text
    !! file in the build tree, replaced atomically; it holds at most one line
    !! per model case (test_index_retain drops removed cases), so it is
    !! bounded by the case count. A missing or damaged file is an empty
    !! index: nothing is reused and no failure is recalled.
    use fortstd_string, only: string_t
    use fo_project_model, only: project_model_t
    use fo_util, only: read_text_file_alloc, make_sibling_tmpfile, delete_tmpfile
    use fo_fs, only: fs_rename, fs_make_dir
    implicit none
    private

    character(len=*), parameter :: MAGIC = 'fo-test-index-v3'
    integer, parameter :: DIGEST_LEN = 64

    type, public :: test_index_t
        integer :: n = 0
        type(string_t), allocatable :: names(:)
        type(string_t), allocatable :: status(:)
        !! Digest and program key of a PASS, empty if unknown or for any
        !! other status.
        type(string_t), allocatable :: digests(:), programs(:)
        !! CPU time (ms), peak resident memory (kB) and bytes written of the
        !! last run of the case; -1 where unknown (#364).
        integer(8), allocatable :: cpu_ms(:), peak_kb(:), write_bytes(:)
    end type test_index_t

    public :: test_index_dir, test_index_load, test_index_save
    public :: test_index_find, test_index_set, test_index_retain
    public :: test_index_set_cost

contains

    function test_index_dir(model, project_dir) result(dir)
        type(project_model_t), intent(in) :: model
        character(len=*), intent(in) :: project_dir
        character(len=:), allocatable :: dir

        dir = trim(project_dir)//'/build'
        if (allocated(model%build_dir)) then
            if (len(model%build_dir) > 0) dir = model%build_dir
        end if
    end function test_index_dir

    subroutine test_index_load(dir, ix)
        character(len=*), intent(in) :: dir
        type(test_index_t), intent(out) :: ix
        character(len=:), allocatable :: text, rest
        type(string_t) :: fields(6)
        integer :: ierr, at, eol, bar, j, ios
        integer(8) :: costs(3)

        allocate (ix%names(0), ix%status(0), ix%digests(0), ix%programs(0))
        allocate (ix%cpu_ms(0), ix%peak_kb(0), ix%write_bytes(0))
        call read_text_file_alloc(dir//'/fo-test-index', text, ierr)
        if (ierr /= 0) return
        at = index(text, achar(10))
        if (at == 0) return
        if (text(1:at - 1) /= MAGIC) return
        at = at + 1
        do while (at <= len(text))
            eol = index(text(at:), achar(10))
            if (eol == 0) exit
            eol = at + eol - 1
            ! status|digest|program|cpu_ms|peak_kb|write_bytes|name
            rest = text(at:eol - 1)
            do j = 1, 6
                bar = index(rest, '|')
                if (bar == 0) exit
                fields(j)%s = rest(1:bar - 1)
                rest = rest(bar + 1:)
            end do
            if (j > 6) then
                do j = 1, 3
                    read (fields(j + 3)%s, *, iostat=ios) costs(j)
                    if (ios /= 0) costs(j) = -1
                end do
                call test_index_set(ix, rest, fields(1)%s, fields(2)%s, fields(3)%s)
                call test_index_set_cost(ix, rest, costs(1), costs(2), costs(3))
            end if
            at = eol + 1
        end do
    end subroutine test_index_load

    subroutine test_index_save(dir, ix, ierr)
        !! Atomic replace; ierr /= 0 leaves the previous file in place.
        character(len=*), intent(in) :: dir
        type(test_index_t), intent(in) :: ix
        integer, intent(out) :: ierr
        character(len=4096) :: temporary
        character(len=:), allocatable :: text
        character(len=80) :: numbers
        integer :: k, unit, ios

        text = MAGIC//achar(10)
        do k = 1, ix%n
            write (numbers, '(i0,"|",i0,"|",i0)') ix%cpu_ms(k), ix%peak_kb(k), &
                ix%write_bytes(k)
            text = text//ix%status(k)%s//'|'//ix%digests(k)%s//'|'// &
                ix%programs(k)%s//'|'// &
                trim(numbers)//'|'//ix%names(k)%s//achar(10)
        end do
        ierr = 1
        call fs_make_dir(dir)
        call make_sibling_tmpfile(dir//'/fo-test-index', temporary)
        open (newunit=unit, file=trim(temporary), status='new', action='write', &
            access='stream', form='unformatted', iostat=ios)
        if (ios /= 0) return
        write (unit, iostat=ios) text
        close (unit)
        if (ios == 0) ierr = fs_rename(trim(temporary), dir//'/fo-test-index')
        if (ierr /= 0) call delete_tmpfile(trim(temporary))
    end subroutine test_index_save

    integer function test_index_find(ix, name) result(k)
        type(test_index_t), intent(in) :: ix
        character(len=*), intent(in) :: name

        do k = 1, ix%n
            if (ix%names(k)%s == name) return
        end do
        k = 0
    end function test_index_find

    subroutine test_index_set(ix, name, status, digest, program)
        !! Record status (and the keys of a PASS) of a case. A name with a
        !! line break or a malformed digest is not recorded.
        type(test_index_t), intent(inout) :: ix
        character(len=*), intent(in) :: name, status, digest
        character(len=*), intent(in), optional :: program
        type(string_t), allocatable :: names(:), statuses(:), digests(:), programs(:)
        integer :: k

        if (len(name) == 0 .or. scan(name, achar(10)//achar(13)) > 0) return
        if (len(digest) /= 0 .and. len(digest) /= DIGEST_LEN) return
        if (len(status) == 0 .or. scan(status, '|'//achar(10)) > 0) return
        if (.not. allocated(ix%cpu_ms)) allocate (ix%cpu_ms(ix%n), &
            ix%peak_kb(ix%n), ix%write_bytes(ix%n), source=-1_8)
        k = test_index_find(ix, name)
        if (k == 0) then
            allocate (names(ix%n + 1), statuses(ix%n + 1), digests(ix%n + 1), &
                programs(ix%n + 1))
            names(1:ix%n) = ix%names(1:ix%n)
            statuses(1:ix%n) = ix%status(1:ix%n)
            digests(1:ix%n) = ix%digests(1:ix%n)
            programs(1:ix%n) = ix%programs(1:ix%n)
            ix%n = ix%n + 1
            k = ix%n
            call move_alloc(names, ix%names)
            call move_alloc(statuses, ix%status)
            call move_alloc(digests, ix%digests)
            call move_alloc(programs, ix%programs)
            ix%cpu_ms = [ix%cpu_ms, -1_8]
            ix%peak_kb = [ix%peak_kb, -1_8]
            ix%write_bytes = [ix%write_bytes, -1_8]
            ix%names(k)%s = name
        end if
        ix%status(k)%s = status
        ix%digests(k)%s = digest
        ix%programs(k)%s = ''
        if (.not. present(program)) return
        if (len_trim(program) == DIGEST_LEN) ix%programs(k)%s = trim(program)
    end subroutine test_index_set

    subroutine test_index_set_cost(ix, name, cpu_ms, peak_kb, write_bytes)
        !! The cost of the last run of a recorded case; -1 = unknown.
        type(test_index_t), intent(inout) :: ix
        character(len=*), intent(in) :: name
        integer(8), intent(in) :: cpu_ms, peak_kb, write_bytes
        integer :: k

        k = test_index_find(ix, name)
        if (k == 0) return
        ix%cpu_ms(k) = cpu_ms
        ix%peak_kb(k) = peak_kb
        ix%write_bytes(k) = write_bytes
    end subroutine test_index_set_cost

    subroutine test_index_retain(ix, model)
        !! Drop the cases the model no longer has.
        use fo_project_model, only: model_find_case
        type(test_index_t), intent(inout) :: ix
        type(project_model_t), intent(in) :: model
        type(test_index_t) :: kept
        integer :: k

        allocate (kept%names(0), kept%status(0), kept%digests(0), kept%programs(0))
        allocate (kept%cpu_ms(0), kept%peak_kb(0), kept%write_bytes(0))
        do k = 1, ix%n
            if (model_find_case(model, ix%names(k)%s) == 0) cycle
            call test_index_set(kept, ix%names(k)%s, ix%status(k)%s, &
                ix%digests(k)%s, ix%programs(k)%s)
            call test_index_set_cost(kept, ix%names(k)%s, ix%cpu_ms(k), &
                ix%peak_kb(k), ix%write_bytes(k))
        end do
        ix = kept
    end subroutine test_index_retain

end module fo_test_index
