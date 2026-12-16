module fo_capabilities
    use, intrinsic :: iso_c_binding, only: c_int
    use fo_util, only: make_tmpfile, delete_tmpfile, json_bool
    use fo_fs, only: fs_make_dir, fs_remove_tree, fs_find_executable
    use fo_process, only: process_run_argv_logged, argv_push, argv_push_split
    use fo_compiler_dialect, only: compiler_dialect, compiler_dialect_t, &
        selected_compiler_command, COMPILER_GFORTRAN, COMPILER_NVFORTRAN, &
        COMPILER_IFX, COMPILER_FLANG
    implicit none
    private
    public :: capabilities_t, detect_capabilities
    public :: capabilities_text, capabilities_json
    public :: compiler_supports_section_splitting

    integer, parameter :: CAP_LEN = 128
    character(len=512), save :: section_probe_command = ''
    character(len=512), save :: section_probe_flags = ''
    logical, save :: section_probe_done = .false.
    logical, save :: section_probe_supported = .false.

    type :: capabilities_t
        character(len=CAP_LEN) :: compiler_id = 'unknown'
        character(len=CAP_LEN) :: compiler_version = ''
        character(len=512) :: compiler_path = ''
        logical :: has_openmp = .false.
        logical :: has_module_output_dir = .false.
        logical :: has_depfile = .false.
        character(len=32) :: parallel_compile_limit = 'module DAG'
    end type capabilities_t

    interface
        subroutine fo_c_detect_nproc(nproc) bind(C, name='fo_c_detect_nproc')
            import :: c_int
            integer(c_int), intent(out) :: nproc
        end subroutine fo_c_detect_nproc
    end interface

contains

    logical function compiler_supports_section_splitting(command, flags) &
            result(supported)
        !! Probe the selected executable: LLVM Flang releases do not all
        !! accept the GNU section flags, even within the same compiler family.
        !! Cache within a build so per-file policy queries never compile again.
        character(len=*), intent(in) :: command, flags
        character(len=512) :: tmpdir, source, object, log
        character(len=:), allocatable :: packed
        integer :: unit, io_status, exitcode, n_args
        logical :: object_exists, cache_hit
        type(compiler_dialect_t) :: dialect

        supported = .false.
        if (len_trim(flags) == 0) return
        ! GNU Fortran has accepted the section flags for decades; only other
        ! families, or other flags, need the probe compile.
        dialect = compiler_dialect(command)
        if (dialect%kind == COMPILER_GFORTRAN .and. &
            trim(flags) == '-ffunction-sections -fdata-sections') then
            supported = .true.
            return
        end if
        !$omp critical (fo_section_probe)
        cache_hit = .false.
        if (section_probe_done) then
            if (trim(command) == trim(section_probe_command) &
                .and. trim(flags) == trim(section_probe_flags)) then
                supported = section_probe_supported
                cache_hit = .true.
            end if
        end if
        if (.not. cache_hit) call read_section_memo(command, flags, supported, cache_hit)
        if (cache_hit .and. .not. section_probe_done) then
            section_probe_command = command
            section_probe_flags = flags
            section_probe_supported = supported
            section_probe_done = .true.
        end if
        if (.not. cache_hit) then
            call make_tmpfile('fo_cap_sections', tmpdir)
            call fs_make_dir(trim(tmpdir))
            source = trim(tmpdir)//'/probe.f90'
            object = trim(tmpdir)//'/probe.o'
            log = trim(tmpdir)//'/probe.log'
            open (newunit=unit, file=source, status='replace', iostat=io_status)
            if (io_status == 0) then
                write (unit, '(a)') 'module fo_section_probe'
                write (unit, '(a)') 'implicit none'
                write (unit, '(a)') 'integer :: value = 3'
                write (unit, '(a)') 'contains'
                write (unit, '(a)') 'integer function get_value()'
                write (unit, '(a)') 'get_value = value'
                write (unit, '(a)') 'end function get_value'
                write (unit, '(a)') 'end module fo_section_probe'
                close (unit)
                n_args = 0
                call argv_push(packed, n_args, trim(command))
                call argv_push_split(packed, n_args, trim(flags))
                call argv_push(packed, n_args, '-c')
                call argv_push(packed, n_args, trim(source))
                call argv_push(packed, n_args, '-o')
                call argv_push(packed, n_args, trim(object))
                call process_run_argv_logged(trim(tmpdir), packed, n_args, &
                    trim(log), .false., 30, exitcode)
                inquire (file=object, exist=object_exists)
                supported = exitcode == 0 .and. object_exists
            end if
            call fs_remove_tree(trim(tmpdir))
            section_probe_command = command
            section_probe_flags = flags
            section_probe_supported = supported
            section_probe_done = .true.
            call write_section_memo(command, flags, supported)
        end if
        !$omp end critical (fo_section_probe)
    end function compiler_supports_section_splitting

    subroutine section_memo_path(command, flags, path, ok)
        !! Memo file keyed by the resolved compiler file (path, size, mtime) and
        !! the flags, so a compiler update probes again and other runs do not.
        use fo_cache, only: cache_root
        use fo_fs, only: fs_realpath, fs_stat
        use fortstd_hash, only: sha256_string
        use, intrinsic :: iso_c_binding, only: c_long_long
        character(len=*), intent(in) :: command, flags
        character(len=*), intent(out) :: path
        logical, intent(out) :: ok
        character(len=512) :: found, resolved, root
        character(len=1200) :: identity
        integer(c_long_long) :: mtime, size

        path = ''
        call fs_find_executable(trim(command), found, ok)
        if (.not. ok) return
        call fs_realpath(trim(found), resolved, ok)
        if (.not. ok) return
        call fs_stat(trim(resolved), mtime, size, ok)
        if (.not. ok) return
        write (identity, '(a,1x,i0,1x,i0,1x,a)') trim(resolved), size, mtime, trim(flags)
        call cache_root(root)
        path = trim(root)//'/compiler/sections-'//sha256_string(trim(identity))
    end subroutine section_memo_path

    subroutine read_section_memo(command, flags, supported, hit)
        character(len=*), intent(in) :: command, flags
        logical, intent(out) :: supported, hit
        character(len=1200) :: path
        character(len=1) :: value
        integer :: unit, ios
        logical :: ok

        supported = .false.
        hit = .false.
        call section_memo_path(command, flags, path, ok)
        if (.not. ok) return
        open (newunit=unit, file=trim(path), status='old', action='read', iostat=ios)
        if (ios /= 0) return
        read (unit, '(a)', iostat=ios) value
        close (unit)
        if (ios /= 0 .or. (value /= 'T' .and. value /= 'F')) return
        supported = value == 'T'
        hit = .true.
    end subroutine read_section_memo

    subroutine write_section_memo(command, flags, supported)
        character(len=*), intent(in) :: command, flags
        logical, intent(in) :: supported
        character(len=1200) :: path
        integer :: unit, ios, slash
        logical :: ok

        call section_memo_path(command, flags, path, ok)
        if (.not. ok) return
        slash = index(path, '/', back=.true.)
        call fs_make_dir(path(1:slash - 1))
        open (newunit=unit, file=trim(path), status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) return
        write (unit, '(a)') merge('T', 'F', supported)
        close (unit)
    end subroutine write_section_memo

    subroutine detect_capabilities(cap)
        type(capabilities_t), intent(out) :: cap

        call detect_compiler_id(cap)
        call detect_compiler_path(cap)
        call probe_openmp(cap)
        call probe_module_output_dir(cap)
        call probe_depfile(cap)
    end subroutine detect_capabilities

    subroutine detect_compiler_id(cap)
        type(capabilities_t), intent(inout) :: cap

        character(len=512) :: line, tmpfile
        character(len=512) :: compiler
        character(len=:), allocatable :: packed
        type(compiler_dialect_t) :: dialect
        integer :: u, iostat, n_args, exitcode

        cap%compiler_id = 'unknown'
        cap%compiler_version = ''
        compiler = trim(selected_compiler_command())
        dialect = compiler_dialect(compiler)
        select case (dialect%kind)
        case (COMPILER_GFORTRAN)
            cap%compiler_id = 'gfortran'
        case (COMPILER_NVFORTRAN)
            cap%compiler_id = 'nvfortran'
        case (COMPILER_IFX)
            cap%compiler_id = 'ifx'
        case (COMPILER_FLANG)
            cap%compiler_id = 'flang'
        end select
        call make_tmpfile('fo_cap_detect', tmpfile)

        n_args = 0
        call argv_push(packed, n_args, trim(compiler))
        call argv_push(packed, n_args, '--version')
        call process_run_argv_logged('', packed, n_args, trim(tmpfile), &
            .false., 120, exitcode)

        open (newunit=u, file=tmpfile, status='old', iostat=iostat)
        if (iostat == 0) then
            read (u, '(a)', iostat=iostat) line
            close (u)
            if (iostat == 0 .and. len_trim(line) > 0) then
                if (index(line, 'LFortran') > 0 .or. index(line, 'lfortran') > 0) then
                    cap%compiler_id = 'lfortran'
                    call extract_version(line, cap%compiler_version)
                else if (dialect%kind == COMPILER_GFORTRAN .or. &
                        index(line, 'GNU Fortran') > 0) then
                    cap%compiler_id = 'gfortran'
                    call extract_version(line, cap%compiler_version)
                else if (dialect%kind == COMPILER_NVFORTRAN .or. &
                        index(line, 'nvfortran') > 0 .or. index(line, 'PGI') > 0) then
                    cap%compiler_id = 'nvfortran'
                    call extract_version(line, cap%compiler_version)
                else if (dialect%kind == COMPILER_IFX .or. index(line, 'ifx') > 0) then
                    cap%compiler_id = 'ifx'
                    call extract_version(line, cap%compiler_version)
                else if (dialect%kind == COMPILER_FLANG .or. index(line, 'flang') > 0) then
                    cap%compiler_id = 'flang'
                    call extract_version(line, cap%compiler_version)
                end if
            end if
        end if
        call delete_tmpfile(tmpfile)
    end subroutine detect_compiler_id

    subroutine detect_compiler_path(cap)
        type(capabilities_t), intent(inout) :: cap
        logical :: found

        call fs_find_executable(trim(selected_compiler_command()), &
            cap%compiler_path, found)
        if (.not. found) cap%compiler_path = ''
    end subroutine detect_compiler_path

    subroutine probe_openmp(cap)
        type(capabilities_t), intent(inout) :: cap

        character(len=512) :: tmpdir, srcfile, tmpfile
        character(len=512) :: compiler
        character(len=:), allocatable :: packed
        type(compiler_dialect_t) :: dialect
        integer :: u, exitcode, n_args

        cap%has_openmp = .false.
        call make_tmpfile('fo_cap_omp', tmpdir)
        call fs_make_dir(trim(tmpdir))

        srcfile = trim(tmpdir)//'/test_omp.f90'
        open (newunit=u, file=srcfile, status='replace')
        write (u, '(a)') 'program test_omp'
        write (u, '(a)') 'use omp_lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'integer :: n'
        write (u, '(a)') 'n = omp_get_max_threads()'
        write (u, '(a)') 'end program test_omp'
        close (u)

        call make_tmpfile('fo_cap_omp_log', tmpfile)
        compiler = trim(selected_compiler_command())
        dialect = compiler_dialect(compiler)
        if (len_trim(dialect%openmp_flag()) == 0) then
            exitcode = 1
        else
            n_args = 0
            call argv_push(packed, n_args, trim(compiler))
            call argv_push_split(packed, n_args, trim(dialect%openmp_flag()))
            call argv_push(packed, n_args, '-o')
            call argv_push(packed, n_args, trim(tmpdir)//'/test_omp')
            call argv_push(packed, n_args, trim(srcfile))
            call process_run_argv_logged('', packed, n_args, trim(tmpfile), &
                .false., 120, exitcode)
        end if

        cap%has_openmp = (exitcode == 0)
        call fs_remove_tree(trim(tmpdir))
        call delete_tmpfile(tmpfile)
    end subroutine probe_openmp

    subroutine probe_module_output_dir(cap)
        type(capabilities_t), intent(inout) :: cap

        cap%has_module_output_dir = .false.
        select case (trim(cap%compiler_id))
        case ('gfortran')
            cap%has_module_output_dir = .true.
        case ('ifx')
            cap%has_module_output_dir = .true.
        case ('flang')
            cap%has_module_output_dir = .true.
        case ('nvfortran')
            cap%has_module_output_dir = .true.
        end select
    end subroutine probe_module_output_dir

    subroutine probe_depfile(cap)
        type(capabilities_t), intent(inout) :: cap

        cap%has_depfile = .false.
        select case (trim(cap%compiler_id))
        case ('gfortran')
            cap%has_depfile = .true.
        case ('ifx')
            cap%has_depfile = .true.
        end select
    end subroutine probe_depfile

    subroutine extract_version(line, version)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: version

        integer :: i, start, fin, n

        version = ''
        n = len_trim(line)
        start = 0
        do i = 1, n
            if (line(i:i) >= '0' .and. line(i:i) <= '9') then
                if (start == 0) start = i
            else if (start > 0 .and. line(i:i) /= '.') then
                exit
            end if
        end do

        if (start > 0) then
            fin = start
            do while (fin <= n)
                if ((line(fin:fin) >= '0' .and. line(fin:fin) <= '9') .or. &
                    line(fin:fin) == '.') then
                    fin = fin + 1
                else
                    exit
                end if
            end do
            fin = fin - 1
            if (fin > start) then
                if (line(fin:fin) == '.') fin = fin - 1
            end if
            version = line(start:fin)
        end if
    end subroutine extract_version

    subroutine capabilities_text(cap, text)
        type(capabilities_t), intent(in) :: cap
        character(len=*), intent(out) :: text

        character(len=5) :: yesno

        text = 'compiler: '//trim(cap%compiler_id)
        if (len_trim(cap%compiler_version) > 0) then
            text = trim(text)//' '//trim(cap%compiler_version)
        end if
        text = trim(text)//char(10)

        yesno = 'no'
        if (cap%has_openmp) yesno = 'yes'
        text = trim(text)//'openmp: '//trim(yesno)//char(10)

        yesno = 'no'
        if (cap%has_module_output_dir) yesno = 'yes'
        text = trim(text)//'module-output-dir: '//trim(yesno)//char(10)

        yesno = 'no'
        if (cap%has_depfile) yesno = 'yes'
        text = trim(text)//'depfile: '//trim(yesno)//char(10)

        text = trim(text)//'parallel-compile-limit: '// &
            trim(cap%parallel_compile_limit)//char(10)
        text = trim(text)//'fo-can-optimize: '// &
            'discovery, scheduling, cache, test runner, diagnostics'//char(10)
        text = trim(text)//'compiler-limited: '// &
            'front-end parse, module generation, codegen'
    end subroutine capabilities_text

    subroutine capabilities_json(cap, json)
        type(capabilities_t), intent(in) :: cap
        character(len=*), intent(out) :: json

        json = '{"compiler":"'//trim(cap%compiler_id)//'"'
        json = trim(json)//',"compiler_version":"'// &
            trim(cap%compiler_version)//'"'
        json = trim(json)//',"compiler_path":"'// &
            trim(cap%compiler_path)//'"'
        json = trim(json)//',"openmp":'//trim(json_bool(cap%has_openmp))
        json = trim(json)//',"module_output_dir":'// &
            trim(json_bool(cap%has_module_output_dir))
        json = trim(json)//',"depfile":'//trim(json_bool(cap%has_depfile))
        json = trim(json)//',"parallel_compile_limit":"'// &
            trim(cap%parallel_compile_limit)//'"'
        json = trim(json)//',"fo_can_optimize":'// &
            '["discovery","scheduling","cache","test_runner","diagnostics"]'
        json = trim(json)//',"compiler_limited":'// &
            '["front_end_parse","module_generation","codegen"]}'
    end subroutine capabilities_json

end module fo_capabilities
