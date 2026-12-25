    ! Shared backend-test helpers, textually included by the split
    ! test_backend* programs (each supplies use-statements + n_pass/n_fail).
    subroutine report(name)
        character(len=*), intent(in) :: name
        write (output_unit, '(a,a,i0,a,i0,a)') trim(name), ': ', &
            n_pass, ' pass, ', n_fail, ' fail'
        call cleanup_backend_cache()
        if (n_fail > 0) stop 1
    end subroutine report

    subroutine run_backend_argv(executable, arguments, log_file, exitcode)
        character(len=*), intent(in) :: executable, arguments(:), log_file
        integer, intent(out) :: exitcode
        character(len=:), allocatable :: packed
        integer :: n_args, i

        n_args = 0
        call argv_push(packed, n_args, trim(executable))
        do i = 1, size(arguments)
            call argv_push(packed, n_args, trim(arguments(i)))
        end do
        call process_run_argv_logged('', packed, n_args, trim(log_file), &
            .false., 60, exitcode)
    end subroutine run_backend_argv

    subroutine set_env(name, value)
        !! Set or clear an environment variable for this process.
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        interface
            function c_setenv(name, value, overwrite) bind(C, name='setenv') &
                    result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*), value(*)
                integer(c_int), value :: overwrite
                integer(c_int) :: ierr
            end function c_setenv
            function c_unsetenv(name) bind(C, name='unsetenv') result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*)
                integer(c_int) :: ierr
            end function c_unsetenv
        end interface
        character(len=*), intent(in) :: name, value
        integer(c_int) :: ierr

        if (len_trim(value) == 0) then
            ierr = c_unsetenv(trim(name)//c_null_char)
        else
            ierr = c_setenv(trim(name)//c_null_char, trim(value)//c_null_char, 1_c_int)
        end if
    end subroutine set_env

    subroutine isolate_backend_cache()
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        interface
            function setenv(name, value, overwrite) bind(C, name='setenv') &
                    result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*), value(*)
                integer(c_int), value :: overwrite
                integer(c_int) :: ierr
            end function setenv
        end interface
        character(len=512) :: cache_dir
        integer(c_int) :: ierr

        call make_tmp_path('fo_backend_cache', cache_dir)
        call fs_make_dir(trim(cache_dir))
        ierr = setenv('FO_CACHE_DIR'//c_null_char, &
                      trim(cache_dir)//c_null_char, 1_c_int)
    end subroutine isolate_backend_cache

    subroutine cleanup_backend_cache()
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        interface
            function unsetenv(name) bind(C, name='unsetenv') result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*)
                integer(c_int) :: ierr
            end function unsetenv
        end interface
        character(len=512) :: cache_dir, tmpdir
        integer :: status, tmp_status
        integer(c_int) :: ierr

        cache_dir = ''
        call get_environment_variable('FO_CACHE_DIR', cache_dir, status=status)
        tmpdir = ''
        call get_environment_variable('TMPDIR', tmpdir, status=tmp_status)
        if (tmp_status == -1) error stop 'TMPDIR exceeds backend fixture buffer'
        if (tmp_status /= 0 .or. len_trim(tmpdir) == 0) tmpdir = '/var/tmp'
        if (status == 0) then
            if (index(trim(cache_dir), &
                trim(tmpdir)//'/fo_backend_cache-') == 1) then
                call remove_tree(cache_dir)
                ierr = unsetenv('FO_CACHE_DIR'//c_null_char)
            end if
        end if
    end subroutine cleanup_backend_cache

    subroutine assert(cond, msg)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: msg

        if (cond) then
            n_pass = n_pass + 1
        else
            n_fail = n_fail + 1
            write (error_unit, '(a,a)') 'FAIL: ', msg
        end if
    end subroutine assert

    subroutine test_detect_fpm()
        type(backend_t) :: b
        integer :: u
        character(len=512) :: project_dir

        call make_tmp_path('fo_test_fpm', project_dir)
        call fs_make_dir(trim(project_dir))
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "test"'
        close (u)

        b = detect_backend(project_dir)
        call assert(b%kind == BACKEND_NATIVE, 'detect fpm.toml -> native project')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_detect_fpm

    subroutine test_detect_fpm_preferred_over_cmake()
        type(backend_t) :: b
        character(len=512) :: tmpdir
        integer :: u

        call make_tmp_path('fo_test_both_manifests', tmpdir)
        call make_dir(tmpdir)
        open (newunit=u, file=trim(tmpdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "both_manifests"'
        close (u)
        open (newunit=u, file=trim(tmpdir)//'/CMakeLists.txt', status='replace')
        close (u)

        b = detect_backend(tmpdir)
        call assert(b%kind == BACKEND_NATIVE, &
            'native backend wins when fpm and CMake manifests coexist')
        call remove_tree(tmpdir)
    end subroutine test_detect_fpm_preferred_over_cmake

    subroutine test_detect_cmake_tests_preferred_over_fpm()
        type(backend_t) :: b
        character(len=512) :: tmpdir
        integer :: u

        call make_tmp_path('fo_test_cmake_tests_and_fpm', tmpdir)
        call make_dir(tmpdir)
        open (newunit=u, file=trim(tmpdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "cmake_test_contract"'
        close (u)
        open (newunit=u, file=trim(tmpdir)//'/CMakeLists.txt', status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'include(CTest)'
        close (u)

        b = detect_backend(tmpdir)
        call assert(b%kind == BACKEND_CMAKE, &
            'CMake test contract wins when both manifests coexist')
        call remove_tree(tmpdir)
    end subroutine test_detect_cmake_tests_preferred_over_fpm

    subroutine test_detect_conditional_cmake_tests_keep_fpm()
        !! fortfem declares enable_testing() only behind an optional feature, so
        !! its default CMake configuration registers no tests; fpm stays authority.
        type(backend_t) :: b
        character(len=512) :: tmpdir
        integer :: u

        call make_tmp_path('fo_test_conditional_ctest', tmpdir)
        call make_dir(tmpdir)
        open (newunit=u, file=trim(tmpdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "conditional_ctest"'
        close (u)
        open (newunit=u, file=trim(tmpdir)//'/CMakeLists.txt', status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') '# enable_testing() in a comment is not a declaration'
        write (u, '(a)') 'if(OPTIONAL_FEATURE)'
        write (u, '(a)') '    enable_testing()'
        write (u, '(a)') 'endif()'
        close (u)
        b = detect_backend(tmpdir)
        call assert(b%kind == BACKEND_NATIVE, &
            'conditional or commented CTest declaration keeps the fpm backend')

        open (newunit=u, file=trim(tmpdir)//'/CMakeLists.txt', status='replace')
        write (u, '(a)') 'if(OPTIONAL_FEATURE)'
        write (u, '(a)') '    message(STATUS "x")'
        write (u, '(a)') 'endif()'
        write (u, '(a)') 'ENABLE_TESTING ()'
        close (u)
        b = detect_backend(tmpdir)
        call assert(b%kind == BACKEND_CMAKE, &
            'top-level CTest declaration after a closed block selects CMake')
        call remove_tree(tmpdir)
    end subroutine test_detect_conditional_cmake_tests_keep_fpm

    subroutine test_detect_fpm_from_child()
        type(backend_t) :: b
        integer :: u
        character(len=512) :: project_dir

        call make_tmp_path('fo_test_fpm_parent', project_dir)
        call fs_make_dir(trim(project_dir)//'/src/nested')
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "test"'
        close (u)

        b = detect_backend(trim(project_dir)//'/src/nested')
        call assert(b%kind == BACKEND_NATIVE, 'detect fpm.toml from child')
        call assert(trim(b%project_dir) == trim(project_dir), &
            'detected project root')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_detect_fpm_from_child

    subroutine test_detect_cmake_from_child()
        type(backend_t) :: b
        integer :: u
        character(len=512) :: project_dir

        call make_tmp_path('fo_test_cmake_parent', project_dir)
        call fs_make_dir(trim(project_dir)//'/src/nested')
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        close (u)

        b = detect_backend(trim(project_dir)//'/src/nested')
        call assert(b%kind == BACKEND_CMAKE, 'detect CMakeLists.txt from child')
        call assert(trim(b%project_dir) == trim(project_dir), &
            'detected CMake project root')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_detect_cmake_from_child

    subroutine test_detect_none()
        type(backend_t) :: b
        character(len=512) :: project_dir

        call make_tmp_path('fo_test_none', project_dir)
        call fs_make_dir(trim(project_dir))

        b = detect_backend(project_dir)
        call assert(b%kind == BACKEND_NONE, 'detect none')
        call assert(len_trim(b%project_dir) == 0, 'detect none has no project root')

        call fs_remove_tree(trim(project_dir))
    end subroutine test_detect_none

    subroutine test_nproc()
        integer :: np

        np = detect_nproc()
        call assert(np >= 1, 'nproc >= 1')
    end subroutine test_nproc

    subroutine test_detect_jobs()
        integer :: jobs

        jobs = detect_jobs()
        call assert(jobs >= 1, 'jobs >= 1')
    end subroutine test_detect_jobs

    subroutine test_fpm_skips_slow_by_default()
        type(backend_t) :: b
        integer :: exitcode
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_gfortran_run', project_dir)
        call make_tmp_path('fo_backend_gfortran', log_file)
        call make_slow_fpm_project(project_dir)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'gfortran build succeeds on simple project')
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'gfortran test skips slow tests')
        call backend_test(b, exitcode, include_slow=.true., log_file=log_file)
        call assert(exitcode /= 0, 'gfortran test --all includes slow tests')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_fpm_skips_slow_by_default

    subroutine test_cmake_build_and_test()
        use fo_test_results, only: MAX_TEST_RESULTS_ENTRIES, &
            parse_test_results, test_result_entry_t
        type(backend_t) :: b
        type(test_result_entry_t), allocatable :: entries(:)
        integer :: exitcode, u
        integer :: n_entries, parse_ierr
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_cmake_build', project_dir)
        call make_tmp_path('fo_backend_cmake_build', log_file)
        call fs_make_dir(trim(project_dir))
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'project(fo_cmake_fixture LANGUAGES Fortran)'
        write (u, '(a)') 'enable_testing()'
        write (u, '(a)') 'add_executable(test_fixture test_fixture.f90)'
        write (u, '(a)') 'add_test(NAME test_fixture COMMAND test_fixture)'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/test_fixture.f90', &
            status='replace')
        write (u, '(a)') 'program test_fixture'
        write (u, '(a)') 'real :: matrix(2, 2)'
        write (u, '(a)') 'matrix = 0.0'
        write (u, '(a)') 'call consume(matrix(1, :))'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine consume(vector)'
        write (u, '(a)') 'real, contiguous, intent(in) :: vector(:)'
        write (u, '(a)') 'if (size(vector) /= 2) error stop 1'
        write (u, '(a)') 'end subroutine consume'
        write (u, '(a)') 'end program test_fixture'
        close (u)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'CMake project builds')
        call assert(file_contains(trim(project_dir)//'/build/CMakeCache.txt', &
            'CMAKE_Fortran_COMPILER:FILEPATH='), &
            'CMake selects its Fortran compiler from the project configuration')
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'CMake project tests pass')
        call parse_test_results(log_file, entries, n_entries, parse_ierr)
        call assert(parse_ierr == 0 .and. n_entries == 1, &
            'CMake test result is reported')
        call assert(trim(entries(1)%name) == 'test_fixture' .and. &
            trim(entries(1)%status) == 'PASS', &
            'CMake passing test has its name and status')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_cmake_build_and_test

    subroutine test_cmake_context_cxx_runtime()
        use fo_process, only: argv_push, process_run_argv_logged
        type(backend_t) :: b
        character(len=512) :: project_dir, log_file, source_file
        character(len=:), allocatable :: packed
        integer :: exitcode, n_args, u

        call make_tmp_path('fo cmake cxx context', project_dir)
        call make_tmp_path('fo cmake cxx context log', log_file)
        call make_dir(project_dir)
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'project(cxx_context LANGUAGES CXX)'
        write (u, '(a)') 'add_executable(context_app main.cpp)'
        close (u)
        source_file = trim(project_dir)//'/main.cpp'
        call write_cpp_runtime(source_file, 'first')

        b = detect_backend(project_dir)
        b%cmake%build_root = 'build dir with spaces'
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'CMake CXX-only project configures with a spaced source/build path')
        n_args = 0
        call argv_push(packed, n_args, 'build dir with spaces/context_app')
        call process_run_argv_logged(project_dir, packed, n_args, log_file, &
            .true., 30, exitcode)
        call assert(exitcode == 0 .and. &
            file_contains(trim(project_dir)//'/runtime.txt', 'first'), &
            'CMake-built CXX executable runs and creates its runtime sentinel')

        call backend_build(b, exitcode, log_file=log_file)
        ! Ninja reports `no work to do`; fo's native build compiles nothing.
        call assert(exitcode == 0 .and. &
            (file_contains(log_file, 'no work to do') .or. &
             file_contains(log_file, 'native CMake compiled 0 source file(s)')), &
            'a repeated CMake build leaves the up-to-date CXX target alone')
        call write_cpp_runtime(source_file, 'edited')
        call backend_build(b, exitcode, log_file=log_file)
        n_args = 0
        call argv_push(packed, n_args, 'build dir with spaces/context_app')
        call process_run_argv_logged(project_dir, packed, n_args, log_file, &
            .true., 30, exitcode)
        call assert(exitcode == 0 .and. &
            file_contains(trim(project_dir)//'/runtime.txt', 'edited'), &
            'editing CXX source rebuilds the executable and changes runtime output')
        call assert(file_contains(trim(project_dir)//'/build dir with spaces/'// &
            'CMakeCache.txt', 'CMAKE_GENERATOR:INTERNAL=Ninja'), &
            'the configured generator is retained in the selected build directory')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_cmake_context_cxx_runtime

    subroutine write_cpp_runtime(path, text)
        character(len=*), intent(in) :: path, text
        integer :: u

        open (newunit=u, file=path, status='replace')
        write (u, '(a)') '#include <fstream>'
        write (u, '(a)') 'int main() {'
        write (u, '(a)') '  std::ofstream out("runtime.txt");'
        write (u, '(a)') '  out << "'//trim(text)//'";'
        write (u, '(a)') '  return out ? 0 : 1;'
        write (u, '(a)') '}'
        close (u)
    end subroutine write_cpp_runtime

    subroutine test_cmake_preset_external_root_hint()
        use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
        interface
            function setenv(name, value, overwrite) bind(C, name='setenv') result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*), value(*)
                integer(c_int), value :: overwrite
                integer(c_int) :: ierr
            end function setenv

            function unsetenv(name) bind(C, name='unsetenv') result(ierr)
                import :: c_char, c_int
                character(kind=c_char), intent(in) :: name(*)
                integer(c_int) :: ierr
            end function unsetenv
        end interface

        type(backend_t) :: b
        character(len=512) :: project_dir, external_root, wrong_root, log_file
        integer :: u, exitcode
        integer(c_int) :: ierr
        logical :: wrong_hint_rejected

        call make_tmp_path('fo cmake preset context', project_dir)
        call make_tmp_path('fo cmake preset context log', log_file)
        external_root = trim(project_dir)//'_external'
        wrong_root = trim(project_dir)//'_wrong'
        call make_dir(project_dir)
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'project(preset_cxx LANGUAGES CXX)'
        write (u, '(a)') 'add_executable(preset_app main.cpp)'
        close (u)
        call write_cpp_runtime(trim(project_dir)//'/main.cpp', 'preset')
        open (newunit=u, file=trim(project_dir)//'/CMakePresets.json', &
            status='replace')
        write (u, '(a)') '{"version":2,"configurePresets":['// &
            '{"name":"external","generator":"Ninja",'// &
            '"binaryDir":"'//trim(external_root)//'"}]}'
        close (u)

        ierr = setenv('FO_CMAKE_CONFIGURE_PRESET'//c_null_char, &
            'external'//c_null_char, 1_c_int)
        ierr = setenv('FO_CMAKE_BUILD_DIR'//c_null_char, &
            trim(external_root)//c_null_char, 1_c_int)
        ierr = unsetenv('FO_CMAKE_BUILD_PRESET'//c_null_char)
        ierr = unsetenv('FO_CMAKE_TEST_PRESET'//c_null_char)
        ierr = unsetenv('FO_CMAKE_GENERATOR'//c_null_char)
        ierr = unsetenv('FO_CMAKE_ARGS'//c_null_char)
        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'CMake configure preset uses an external build-root locator hint')
        call assert(b%cmake%has_codemodel .and. b%cmake%request_seen .and. &
            trim(b%cmake%reported_generator) == 'Ninja', &
            'preset File API reply is current at the hinted build root')

        call make_dir(wrong_root)
        open (newunit=u, file=trim(wrong_root)//'/CMakeCache.txt', &
            status='replace')
        write (u, '(a)') 'CMAKE_HOME_DIRECTORY:INTERNAL='// &
            trim(wrong_root)//'_source'
        write (u, '(a)') 'CMAKE_GENERATOR:INTERNAL=Ninja'
        close (u)
        ierr = setenv('FO_CMAKE_BUILD_DIR'//c_null_char, &
            trim(wrong_root)//c_null_char, 1_c_int)
        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        wrong_hint_rejected = .false.
        if (exitcode /= 0 .and. allocated(b%cmake%error)) &
            wrong_hint_rejected = index(b%cmake%error, 'different source') > 0
        call assert(wrong_hint_rejected, &
            'a locator hint for another source tree is rejected')

        ierr = unsetenv('FO_CMAKE_CONFIGURE_PRESET'//c_null_char)
        ierr = unsetenv('FO_CMAKE_BUILD_DIR'//c_null_char)
        call remove_tree(project_dir)
        call remove_tree(external_root)
        call remove_tree(wrong_root)
        call fs_remove_file(trim(log_file))
    end subroutine test_cmake_preset_external_root_hint

    subroutine test_cmake_named_test_rebuilds_changed_source()
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_cmake_named_rebuild', project_dir)
        call make_tmp_path('fo_backend_cmake_named_rebuild', log_file)
        call fs_make_dir(trim(project_dir))
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'project(fo_cmake_named_rebuild LANGUAGES Fortran)'
        write (u, '(a)') 'enable_testing()'
        write (u, '(a)') 'add_executable(test_fixture test_fixture.f90)'
        write (u, '(a)') 'add_test(NAME test_fixture COMMAND test_fixture)'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/test_fixture.f90', &
            status='replace')
        write (u, '(a)') 'program test_fixture'
        write (u, '(a)') 'end program test_fixture'
        close (u)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'CMake named-rebuild fixture builds')
        open (newunit=u, file=trim(project_dir)//'/test_fixture.f90', &
            status='replace')
        write (u, '(a)') 'program test_fixture'
        write (u, '(a)') 'this is not valid Fortran'
        write (u, '(a)') 'end program test_fixture'
        close (u)
        names(1) = 'test_fixture'
        call backend_test_names(b, names, 1, exitcode, log_file=log_file)
        call assert(exitcode /= 0, &
            'CMake named test rejects a changed source that does not compile')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_cmake_named_test_rebuilds_changed_source

    subroutine test_cmake_named_rejects_source_name()
        !! A source-file name is no CTest name; affected selection maps
        !! sources to registered cases through the project model.
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_cmake_affected', project_dir)
        call make_tmp_path('fo_backend_cmake_affected', log_file)
        call fs_make_dir(trim(project_dir))
        open (newunit=u, file=trim(project_dir)//'/CMakeLists.txt', &
            status='replace')
        write (u, '(a)') 'cmake_minimum_required(VERSION 3.20)'
        write (u, '(a)') 'project(fo_cmake_affected LANGUAGES Fortran)'
        write (u, '(a)') 'enable_testing()'
        write (u, '(a)') 'add_executable(test_source_name test_source_name.f90)'
        write (u, '(a)') 'add_test(NAME registered_test_name COMMAND test_source_name)'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/test_source_name.f90', &
            status='replace')
        write (u, '(a)') 'program test_source_name'
        write (u, '(a)') 'end program test_source_name'
        close (u)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        names(1) = 'test_source_name'
        call backend_test_names(b, names, 1, exitcode, log_file=log_file)
        call assert(exitcode /= 0, &
            'CMake named dispatch rejects an unmatched source name')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_cmake_named_rejects_source_name

    subroutine test_gfortran_named_tests_select_requested()
        type(backend_t) :: b
        integer :: exitcode
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_gfortran_named', project_dir)
        call make_tmp_path('fo_backend_gfortran_named', log_file)
        call make_named_fpm_project(project_dir)

        b = detect_backend(project_dir)
        names(1) = 'test_a'
        call backend_test_names(b, names, 1, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'gfortran named tests run selected test only')
        call assert(file_contains(log_file, 'selected test ran'), &
            'gfortran named log includes selected test output')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_named_tests_select_requested

    subroutine test_gfortran_named_test_restores_cached_object()
        integer :: exitcode, n_first, n_second
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_gfortran_named_cache', project_dir)
        call make_tmp_path('fo_backend_gfortran_named_cache', log_file)
        call make_named_fpm_project(project_dir)

        names(1) = 'test_a'
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1, &
            n_compiled=n_first)
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1, &
            n_compiled=n_second)

        call assert(exitcode == 0, 'gfortran named cached test succeeds')
        call assert(n_first > 0, 'gfortran named test first run compiles')
        call assert(n_second == 0, &
            'gfortran named test second run restores test object')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_named_test_restores_cached_object

    subroutine test_gfortran_recovers_from_root_mod_shadow()
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_gfortran_stale_mod', project_dir)
        call make_tmp_path('fo_backend_gfortran_stale_mod', log_file)
        call make_simple_fpm_project(project_dir)

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'character(len=*), parameter :: stale_mod_fixture = "'// &
            trim(project_dir)//'"'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/consumer.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module consumer'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine call_noop()'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'end subroutine call_noop'
        write (u, '(a)') 'end module consumer'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/lib.mod', status='replace')
        write (u, '(a)') 'not a gfortran module'
        close (u)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'gfortran build recovers from root .mod shadow')
        call assert(file_contains(log_file, 'fortran.linter.modOutput'), &
            'stale root module hint reaches build log')
        call assert(.not. file_exists(trim(project_dir)//'/lib.mod'), &
            'stale root module is removed after matched failure')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_recovers_from_root_mod_shadow

    subroutine test_gfortran_restores_deleted_outputs()
        integer :: exitcode, n_first, n_restore
        character(len=512) :: project_dir, log_file
        logical :: obj_exists, mod_exists

        call make_tmp_path('fo_test_gfortran_restore', project_dir)
        call make_tmp_path('fo_backend_gfortran_restore', log_file)
        call make_simple_fpm_project(project_dir)
        call rewrite_lib_unique(project_dir)

        call gfortran_build(project_dir, log_file, exitcode, n_first)
        call assert(exitcode == 0 .and. n_first > 0, &
            'gfortran restore fixture first build compiles')
        call fs_remove_tree(trim(project_dir)//'/build/fo/obj')
        call fs_remove_tree(trim(project_dir)//'/build/fo/mod')
        call gfortran_build(project_dir, log_file, exitcode, n_restore)
        call assert(exitcode == 0 .and. n_restore == 0, &
            'deleted outputs restore without recompiling')
        inquire (file=trim(project_dir)//'/build/fo/obj/src_lib.f90.o', &
            exist=obj_exists)
        inquire (file=trim(project_dir)//'/build/fo/mod/lib.mod', exist=mod_exists)
        call assert(obj_exists .and. mod_exists, &
            'deleted object and module outputs are restored')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_restores_deleted_outputs

    subroutine test_gfortran_app_main_keeps_package_name()
        !! Regression: with several app programs, app/main.f90 must take the
        !! package name and every other app program its own stem -- regardless
        !! of source order. A program sorting before main.f90 used to steal the
        !! package binary (e.g. span_mismatch_sub linked as `tx`).
        integer :: exitcode, n_first, u
        character(len=512) :: project_dir, log_file, out_file, line

        call make_tmp_path('fo_test_appname', project_dir)
        call make_tmp_path('fo_backend_appname', log_file)
        call make_tmp_path('fo_appname_out', out_file)

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/app')
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "appnamepkg"'
        close (u)
        ! Sorts before main.f90; this is the program that used to steal the name.
        open (newunit=u, file=trim(project_dir)//'/app/aaa_extra.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'program aaa_extra'
        write (u, '(a)') "print '(a)', 'FO_APPNAME_EXTRA'"
        write (u, '(a)') 'end program aaa_extra'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/app/main.f90', status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'program main'
        write (u, '(a)') "print '(a)', 'FO_APPNAME_MAIN'"
        write (u, '(a)') 'end program main'
        close (u)

        call gfortran_build(project_dir, log_file, exitcode, n_first)
        call assert(exitcode == 0 .and. n_first > 0, &
            'appname fixture builds')

        ! The package binary must be main, not the alphabetically-first program.
        call run_capture(trim(project_dir)//'/build/fo/bin/appnamepkg', &
            trim(out_file), line)
        call assert(trim(line) == 'FO_APPNAME_MAIN', &
            'package binary is app/main.f90, not the first app source')
        ! The other program is named by its own stem, cleanly (no app_ prefix).
        call run_capture(trim(project_dir)//'/build/fo/bin/aaa_extra', &
            trim(out_file), line)
        call assert(trim(line) == 'FO_APPNAME_EXTRA', &
            'non-main app program is named by its source stem')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
        call fs_remove_file(trim(out_file))
    end subroutine test_gfortran_app_main_keeps_package_name

    subroutine run_capture(exe, out_file, first_line)
        !! Run exe, capturing its first stdout line. Empty if exe is missing.
        character(len=*), intent(in) :: exe, out_file
        character(len=*), intent(out) :: first_line
        integer :: u, ios
        logical :: exists

        first_line = ''
        inquire (file=trim(exe), exist=exists)
        if (.not. exists) return
        call run_to_file(trim(exe), trim(out_file))
        open (newunit=u, file=trim(out_file), status='old', iostat=ios)
        if (ios /= 0) return
        read (u, '(a)', iostat=ios) first_line
        close (u)
    end subroutine run_capture

    subroutine test_gfortran_flags_change_action_id()
        integer :: exitcode, n_first, n_same, n_changed
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_gfortran_flags', project_dir)
        call make_tmp_path('fo_backend_gfortran_flags', log_file)
        call make_simple_fpm_project(project_dir)
        call rewrite_lib_unique(project_dir)

        call gfortran_build(project_dir, log_file, exitcode, n_first, '-O0')
        call assert(exitcode == 0 .and. n_first > 0, &
            'gfortran flags fixture first build compiles')
        call gfortran_build(project_dir, log_file, exitcode, n_same, '-O0')
        call assert(exitcode == 0 .and. n_same == 0, &
            'same flags restore from action cache')
        call gfortran_build(project_dir, log_file, exitcode, n_changed, '-O3')
        call assert(exitcode == 0 .and. n_changed > 0, &
            'changed flags miss action cache')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_flags_change_action_id

    subroutine test_gfortran_compiler_identity_changes_action_id()
        integer :: exitcode, n_first, n_same, n_changed
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_gfortran_compiler_id', project_dir)
        call make_tmp_path('fo_backend_gfortran_compiler_id', log_file)
        call make_simple_fpm_project(project_dir)
        call rewrite_lib_unique(project_dir)

        call gfortran_build(project_dir, log_file, exitcode, n_first, &
            compiler_id='compiler-a')
        call assert(exitcode == 0 .and. n_first > 0, &
            'compiler identity fixture first build compiles')
        call gfortran_build(project_dir, log_file, exitcode, n_same, &
            compiler_id='compiler-a')
        call assert(exitcode == 0 .and. n_same == 0, &
            'same compiler identity restores from action cache')
        call gfortran_build(project_dir, log_file, exitcode, n_changed, &
            compiler_id='compiler-b')
        call assert(exitcode == 0 .and. n_changed > 0, &
            'changed compiler identity misses action cache')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_compiler_identity_changes_action_id

    subroutine rewrite_lib_unique(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'character(len=*), parameter :: fixture = "'// &
            trim(project_dir)//'"'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)
    end subroutine rewrite_lib_unique

    subroutine test_gfortran_private_change_keeps_dependent_cached()
        integer :: exitcode, n_first, n_update
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_private_change', project_dir)
        call make_tmp_path('fo_backend_private_change', log_file)
        call make_two_module_project(project_dir)

        call gfortran_build(project_dir, log_file, exitcode, n_first)
        call assert(exitcode == 0 .and. n_first == 2, &
            'private change fixture first build compiles two modules')
        call write_lib_private_body(project_dir, 2)
        call gfortran_build(project_dir, log_file, exitcode, n_update)
        call assert(exitcode == 0 .and. n_update == 1, &
            'private implementation change does not rebuild dependent')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_private_change_keeps_dependent_cached

    subroutine test_gfortran_interface_change_rebuilds_dependent()
        integer :: exitcode, n_first, n_update
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_interface_change', project_dir)
        call make_tmp_path('fo_backend_interface_change', log_file)
        call make_two_module_project(project_dir)

        call gfortran_build(project_dir, log_file, exitcode, n_first)
        call assert(exitcode == 0 .and. n_first == 2, &
            'interface change fixture first build compiles two modules')
        call write_lib_interface(project_dir)
        call gfortran_build(project_dir, log_file, exitcode, n_update)
        call assert(exitcode == 0 .and. n_update == 2, &
            'interface change rebuilds dependent module')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_interface_change_rebuilds_dependent

    subroutine test_gfortran_parallel_test_loop_restores_cached_objects()
        integer :: exitcode, n_first, n_second, unit, ios, i, attempt
        character(len=512) :: project_dir, log_file
        character(len=1024) :: diagnostic

        ! Fresh actions repeatedly expose compiler-command packing races.
        do attempt = 1, 4
            call make_tmp_path('fo_test_parallel_tests', project_dir)
            call make_tmp_path('fo_backend_parallel_tests', log_file)
            call make_many_test_fpm_project(project_dir, 8)

            call native_test_run(project_dir, log_file, exitcode, n_compiled=n_first)
            if (exitcode /= 0) then
                write (error_unit, '(a,i0)') 'parallel test first-run exit: ', exitcode
                open (newunit=unit, file=trim(log_file), status='old', &
                    action='read', iostat=ios)
                if (ios == 0) then
                    do i = 1, 60
                        read (unit, '(a)', iostat=ios) diagnostic
                        if (ios /= 0) exit
                        write (error_unit, '(a)') trim(diagnostic)
                    end do
                    close (unit)
                end if
            end if
            call assert(exitcode == 0, 'parallel gfortran test suite succeeds')
            call assert(n_first == 8, 'parallel gfortran test first run compiles')

            call native_test_run(project_dir, log_file, exitcode, n_compiled=n_second)
            call assert(exitcode == 0, 'parallel gfortran test suite rerun succeeds')
            call assert(n_second == 0, &
                'parallel gfortran test second run restores tests')

            call remove_tree(project_dir)
            call fs_remove_file(trim(log_file))
        end do
    end subroutine test_gfortran_parallel_test_loop_restores_cached_objects

    subroutine test_gfortran_test_links_helper_modules_and_lib()
        !! A test program that uses a module-only helper file under test/ and a
        !! library module whose name starts with test_ must build and link: the
        !! helper module is compiled and linked, and the test_-named library
        !! module is part of the library (not mistaken for a test). Mirrors fpm.
        integer :: exitcode
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_helpers_link', project_dir)
        call make_tmp_path('fo_backend_helpers_link', log_file)
        call make_helper_module_project(project_dir)

        call native_test_run(project_dir, log_file, exitcode)
        call assert(exitcode == 0, &
            'test links module-only test helper and test_ library module')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_test_links_helper_modules_and_lib

    subroutine test_gfortran_named_test_links_helper_modules()
        !! fo test <target> must compile and link sibling helper modules from
        !! test/ that the selected test program uses. Mirrors fpm test <target>.
        integer :: exitcode
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_helpers_named', project_dir)
        call make_tmp_path('fo_backend_helpers_named', log_file)
        call make_helper_module_project(project_dir)

        names(1) = 'test_uses_helpers'
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1)
        call assert(exitcode == 0, &
            'named test links module-only test helper')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_named_test_links_helper_modules

    subroutine test_gfortran_named_test_links_external_helpers()
        integer :: exitcode, u
        character(len=512) :: project_dir, log_file
        character(len=128) :: names(1)

        call make_tmp_path('fo_test_external_helpers', project_dir)
        call make_tmp_path('fo_backend_external_helpers', log_file)
        call make_helper_module_project(project_dir)
        ! Only the external procedure uses this module: its USE closure must
        ! be compiled even though the selected main has no module dependency.
        open (newunit=u, file=trim(project_dir)//'/test/kernel.f90', &
            status='replace')
        write (u, '(a)') 'subroutine kernel(value)'
        write (u, '(a)') 'use test_support, only: support_value'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'integer, intent(out) :: value'
        write (u, '(a)') 'value = support_value()'
        write (u, '(a)') 'end subroutine kernel'
        close (u)
        ! A module and an external function may also share one source.
        open (newunit=u, file=trim(project_dir)//'/test/mixed.f90', &
            status='replace')
        write (u, '(a)') 'module unused_sibling'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'end module unused_sibling'
        write (u, '(a)') 'integer function adjustment()'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'adjustment = 2'
        write (u, '(a)') 'end function adjustment'
        close (u)
        ! An unrelated pure module must stay outside the selected closure.
        open (newunit=u, file=trim(project_dir)//'/test/unrelated.f90', &
            status='replace')
        write (u, '(a)') 'module unrelated'
        write (u, '(a)') 'use missing_unrelated_dependency'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'end module unrelated'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/test/test_uses_helpers.f90', &
            status='replace')
        write (u, '(a)') 'program test_uses_helpers'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'integer :: value'
        write (u, '(a)') 'interface'
        write (u, '(a)') 'subroutine kernel(value)'
        write (u, '(a)') 'integer, intent(out) :: value'
        write (u, '(a)') 'end subroutine kernel'
        write (u, '(a)') 'integer function adjustment()'
        write (u, '(a)') 'end function adjustment'
        write (u, '(a)') 'end interface'
        write (u, '(a)') 'call kernel(value)'
        write (u, '(a)') 'if (value + adjustment() /= 3) error stop 1'
        write (u, '(a)') 'end program test_uses_helpers'
        close (u)

        names(1) = 'test_uses_helpers'
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1)
        call assert(exitcode == 0, &
            'named test links external and mixed helpers with their USE closure')
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1)
        call assert(exitcode == 0, 'warm external helper test succeeds')

        open (newunit=u, file=trim(project_dir)//'/test/kernel.f90', &
            status='replace')
        write (u, '(a)') 'subroutine kernel(value)'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'integer, intent(out) :: value'
        write (u, '(a)') 'value = 99'
        write (u, '(a)') 'end subroutine kernel'
        close (u)
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1)
        call assert(exitcode /= 0, 'changed external helper invalidates linked result')
        call fs_remove_file(trim(project_dir)//'/test/kernel.f90')
        call native_test_run(project_dir, log_file, exitcode, names=names, n_names=1)
        call assert(exitcode /= 0, 'undefined external helper remains a link failure')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_named_test_links_external_helpers

    subroutine test_gfortran_builds_path_dependency()
        !! A project with a path dependency compiles the dependency's library
        !! sources through fo's own cache and links them, with no prior fpm
        !! build of build/dependencies. The app prints a value defined in the
        !! dep, and a warm rebuild leaves the dep object untouched (cached).
        type(backend_t) :: b
        integer :: exitcode, u, ios
        character(len=512) :: base, libdir, appdir, log_file, outfile, depobj
        character(len=64) :: line
        integer(c_long_long) :: mtime_a, mtime_b, bin_a, bin_b

        call make_tmp_path('fo_test_pathdep', base)
        libdir = trim(base)//'/lib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_pathdep', log_file)

        call fs_make_dir(trim(libdir)//'/src')
        call fs_make_dir(trim(appdir)//'/app')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "deplib"'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/depmod.f90', status='replace')
        write (u, '(a)') 'module depmod'
        write (u, '(a)') '  use iso_c_binding, only: c_int'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer(c_int) function dep_value() &'
        write (u, '(a)') '      bind(C, name="fo_backend_dep_value")'
        write (u, '(a)') '    dep_value = 7'
        write (u, '(a)') '  end function dep_value'
        write (u, '(a)') 'end module depmod'
        close (u)
        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "depapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'deplib = { path = "../lib" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  use depmod, only: dep_value'
        write (u, '(a)') '  print "(i0)", dep_value()'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(appdir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'project with path dependency builds + links')

        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(appdir)//'/build/fo/bin/depapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '7', &
            'binary links path dep and prints the dep value')

        ! warm rebuild must not recompile the cached dep object, nor relink the
        ! unchanged binary (the link cache leaves a matching output untouched)
        depobj = ''
        call object_defining_symbol(trim(appdir)//'/build/fo/obj', &
            'fo_backend_dep_value', depobj)
        mtime_a = file_mtime(depobj)
        bin_a = file_mtime(trim(appdir)//'/build/fo/bin/depapp')
        call backend_build(b, exitcode, log_file=log_file)
        mtime_b = file_mtime(depobj)
        bin_b = file_mtime(trim(appdir)//'/build/fo/bin/depapp')
        call assert(exitcode == 0, 'warm rebuild of path-dep project succeeds')
        call assert(mtime_a > 0 .and. mtime_a == mtime_b, &
            'warm rebuild leaves cached dep object untouched')
        call assert(bin_a > 0 .and. bin_a == bin_b, &
            'warm rebuild leaves the unchanged binary unrelinked (link cache)')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_builds_path_dependency

    subroutine test_gfortran_names_binary_from_manifest_executable()
        !! An explicit [[executable]] entry names the linked binary, so
        !! `main = "main.f90"` under `name = "demo"` links to bin/demo, not to
        !! the package name. Regression for `fo exec demo` failing to resolve.
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: base, log_file, demo_bin, app_bin, pkg_bin
        logical :: demo_exists, app_exists, pkg_exists

        call make_tmp_path('fo_test_exename', base)
        call make_tmp_path('fo_backend_exename', log_file)
        call make_dir(trim(base)//'/app')
        open (newunit=u, file=trim(base)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "pkg_name"'
        write (u, '(a)') '[[executable]]'
        write (u, '(a)') 'name = "demo"'
        write (u, '(a)') 'source-dir = "app"'
        write (u, '(a)') 'main = "main.f90"'
        close (u)
        open (newunit=u, file=trim(base)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  print "(a)", "ok"'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(base)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'project with [[executable]] name builds')

        demo_bin = trim(base)//'/build/fo/bin/demo'
        app_bin = trim(base)//'/build/fo/app/demo'
        pkg_bin = trim(base)//'/build/fo/bin/pkg_name'
        inquire (file=trim(demo_bin), exist=demo_exists)
        inquire (file=trim(app_bin), exist=app_exists)
        inquire (file=trim(pkg_bin), exist=pkg_exists)
        call assert(demo_exists, 'binary named from [[executable]].name (demo)')
        call assert(app_exists, 'app binary available at fpm-compatible path')
        call assert(.not. pkg_exists, 'no package-named binary when name is set')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_names_binary_from_manifest_executable

    subroutine test_gfortran_path_dep_ignores_coexisting_fpm_tree()
        !! fo compiles a path dependency natively into build/fo/obj. When a
        !! sibling fpm build/gfortran_* tree holds the same module object,
        !! harvesting it too would link both copies (multiple definition).
        !! Regression: path-dep objects from a coexisting fpm tree must not be
        !! collected, so the link stays single-copy.
        type(backend_t) :: b
        integer :: exitcode, u, ios
        character(len=512) :: base, libdir, appdir, log_file, outfile
        character(len=512) :: depobj, fakedir
        character(len=64) :: line

        ! The scratch prefix must not contain '_test_' or '_app_': dep-object
        ! harvesting filters those markers against the full path.
        call make_tmp_path('fo_coexist_dep', base)
        libdir = trim(base)//'/mylib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_coexist', log_file)

        call make_dir(trim(libdir)//'/src')
        call make_dir(trim(appdir)//'/app')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "mylib"'
        close (u)
        ! A procedure (not a parameter) defines a real linker symbol, so two
        ! linked copies of this object collide; a parameter would inline away.
        open (newunit=u, file=trim(libdir)//'/src/foo.f90', status='replace')
        write (u, '(a)') 'module foo'
        write (u, '(a)') '  use iso_c_binding, only: c_int'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer(c_int) function foo_value() &'
        write (u, '(a)') '      bind(C, name="fo_backend_foo_value")'
        write (u, '(a)') '    foo_value = 11'
        write (u, '(a)') '  end function foo_value'
        write (u, '(a)') 'end module foo'
        close (u)
        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "coexapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'mylib = { path = "../mylib" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  use foo, only: foo_value'
        write (u, '(a)') '  print "(i0)", foo_value()'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(appdir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'native path-dep build succeeds')

        ! Fabricate a coexisting fpm tree: an fpm-named duplicate of the dep
        ! object under a build/gfortran_* dir, exactly what find_dep_artifacts
        ! harvests. Copying fo's own object guarantees identical symbols.
        depobj = ''
        call object_defining_symbol(trim(appdir)//'/build/fo/obj', &
            'fo_backend_foo_value', depobj)
        call assert(len_trim(depobj) > 0, 'native dep object present in build/fo/obj')
        fakedir = trim(appdir)//'/build/gfortran_FADE/coexapp'
        call make_dir(fakedir)
        call copy_file(trim(depobj), trim(fakedir)//'/.._mylib_src_foo.f90.o')
        ! Drop the linked binary so the rebuild must relink from the object set
        ! (which now includes the harvested duplicate) rather than cache-hit.
        call fs_remove_file(trim(appdir)//'/build/fo/bin/coexapp')
        block
            logical :: fake_exists
            inquire (file=trim(fakedir)//'/.._mylib_src_foo.f90.o', &
                exist=fake_exists)
            call assert(fake_exists, 'fabricated fpm-tree object exists')
        end block

        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'harvested duplicate of a native dep object is not double-linked')

        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(appdir)//'/build/fo/bin/coexapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '11', &
            'coexist-tree binary links dep once and prints the dep value')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_path_dep_ignores_coexisting_fpm_tree

    subroutine test_gfortran_test_link_ignores_coexisting_fpm_tree()
        !! The test-link path must also skip a path dep's objects from a
        !! coexisting fpm build/gfortran_* tree. Otherwise `fo test` links the
        !! native and harvested copies of every dep module twice.
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: base, libdir, appdir, log_file, depobj, fakedir

        call make_tmp_path('fo_coexist_dep_t', base)
        libdir = trim(base)//'/mylib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_coexist_t', log_file)

        call make_dir(trim(libdir)//'/src')
        call make_dir(trim(appdir)//'/app')
        call make_dir(trim(appdir)//'/test')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "mylib"'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/foo.f90', status='replace')
        write (u, '(a)') 'module foo'
        write (u, '(a)') '  use iso_c_binding, only: c_int'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer(c_int) function foo_value() &'
        write (u, '(a)') '      bind(C, name="fo_backend_foo_value")'
        write (u, '(a)') '    foo_value = 11'
        write (u, '(a)') '  end function foo_value'
        write (u, '(a)') 'end module foo'
        close (u)
        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "coexapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'mylib = { path = "../mylib" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  print "(a)", "ok"'
        write (u, '(a)') 'end program main'
        close (u)
        open (newunit=u, file=trim(appdir)//'/test/check.f90', status='replace')
        write (u, '(a)') 'program check'
        write (u, '(a)') '  use foo, only: foo_value'
        write (u, '(a)') '  if (foo_value() /= 11) stop 1'
        write (u, '(a)') 'end program check'
        close (u)

        b = detect_backend(appdir)
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'path-dep project with a test builds+tests')

        ! The test build compiled the dep natively; fabricate an fpm-tree
        ! duplicate of that object next to it.
        depobj = ''
        call object_defining_symbol(trim(appdir)//'/build/fo/obj', &
            'fo_backend_foo_value', depobj)
        call assert(len_trim(depobj) > 0, 'native dep object present after test build')
        fakedir = trim(appdir)//'/build/gfortran_FADE/coexapp'
        call make_dir(fakedir)
        call copy_file(trim(depobj), trim(fakedir)//'/.._mylib_src_foo.f90.o')
        ! use_cache=.false. forces a real link (a cache hit would otherwise skip
        ! relinking the test binary and hide the duplicate-object regression).
        call backend_test(b, exitcode, log_file=log_file, use_cache=.false.)
        call assert(exitcode == 0, &
            'test links dep once despite coexisting fpm tree')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_test_link_ignores_coexisting_fpm_tree

    subroutine test_gfortran_test_drops_stale_path_dep_objects()
        type(backend_t) :: b
        integer :: exitcode
        character(len=512) :: base, dep_a, dep_b, appdir, log_file

        call make_tmp_path('fo_dep_switch', base)
        dep_a = trim(base)//'/dep_a'
        dep_b = trim(base)//'/dep_b'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_dep_switch', log_file)

        call write_switch_dep(dep_a, 11)
        call write_switch_dep(dep_b, 22)
        call write_switch_app(appdir, '../dep_a', 11)

        b = detect_backend(appdir)
        call backend_test(b, exitcode, log_file=log_file, use_cache=.false.)
        call assert(exitcode == 0, 'path-dep switch fixture first test passes')

        call write_switch_app(appdir, '../dep_b', 22)
        call backend_test(b, exitcode, log_file=log_file, use_cache=.false.)
        call assert(exitcode == 0, &
            'test link drops stale object from old path dependency')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_test_drops_stale_path_dep_objects

    subroutine write_switch_dep(depdir, value)
        character(len=*), intent(in) :: depdir
        integer, intent(in) :: value

        integer :: u
        character(len=32) :: value_text

        write (value_text, '(i0)') value
        call make_dir(trim(depdir)//'/src')
        open (newunit=u, file=trim(depdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "mylib"'
        close (u)
        open (newunit=u, file=trim(depdir)//'/src/foo.f90', status='replace')
        write (u, '(a)') 'module foo'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function foo_value()'
        write (u, '(a)') '    foo_value = '//trim(value_text)
        write (u, '(a)') '  end function foo_value'
        write (u, '(a)') 'end module foo'
        close (u)
    end subroutine write_switch_dep

    subroutine write_switch_app(appdir, dep_path, expected)
        character(len=*), intent(in) :: appdir, dep_path
        integer, intent(in) :: expected

        integer :: u
        character(len=32) :: expected_text

        write (expected_text, '(i0)') expected
        call make_dir(trim(appdir)//'/test')
        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "switchapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'mylib = { path = "'//trim(dep_path)//'" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/test/check.f90', status='replace')
        write (u, '(a)') 'program check'
        write (u, '(a)') '  use foo, only: foo_value'
        write (u, '(a)') '  if (foo_value() /= '//trim(expected_text)//') stop 1'
        write (u, '(a)') 'end program check'
        close (u)
    end subroutine write_switch_app

    subroutine test_gfortran_link_failure_reports_fail()
        integer :: exitcode, u
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_link_fail', project_dir)
        call make_tmp_path('fo_backend_link_fail', log_file)
        call make_dir(trim(project_dir)//'/src')
        call make_dir(trim(project_dir)//'/test')
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "linkfail"'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'end module lib'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/test/check.f90', &
            status='replace')
        write (u, '(a)') 'program check'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'interface'
        write (u, '(a)') '  subroutine missing_symbol() bind(C, name="missing_symbol")'
        write (u, '(a)') '  end subroutine missing_symbol'
        write (u, '(a)') 'end interface'
        write (u, '(a)') 'call missing_symbol()'
        write (u, '(a)') 'end program check'
        close (u)

        call native_test_run(project_dir, log_file, exitcode, use_cache=.false.)
        call assert(exitcode /= 0, 'link-failure fixture fails')
        call assert(file_contains(log_file, 'missing_symbol'), &
            'link failure names the unresolved symbol in the build log')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_link_failure_reports_fail

    subroutine test_gfortran_bootstraps_git_dependency()
        type(backend_t) :: b
        integer :: exitcode, u, ios, path_status, path_length, compile_exit
        integer :: n_calls
        character(len=512) :: base, leafdir, libdir, appdir, log_file, outfile
        character(len=512) :: compiler, real_fpm, wrapper_dir, fpm_log
        character(len=512) :: wrapper, compile_log, source_root
        character(:), allocatable :: prior_path
        character(len=512) :: line
        character(len=512) :: marker_direct, marker_leaf
        character(len=80) :: identity_direct, identity_leaf
        logical :: compiler_found, fpm_found, exists

        call make_tmp_path('fo_test_gitdep', base)
        leafdir = trim(base)//'/leaf'
        libdir = trim(base)//'/lib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_gitdep', log_file)
        wrapper_dir = trim(base)//'/bin'
        fpm_log = trim(base)//'/fpm.log'
        wrapper = trim(wrapper_dir)//'/fpm'
        call make_tmp_path('fo_backend_gitdep_compile', compile_log)

        call fs_find_executable('gfortran', compiler, compiler_found)
        call fs_find_executable('fpm', real_fpm, fpm_found)
        call assert(compiler_found .and. fpm_found, &
            'git dependency oracle has its task compiler and fpm pin')
        if (.not. compiler_found .or. .not. fpm_found) return
        call process_getcwd(source_root, ios)
        if (ios /= 0) then
            call assert(.false., 'git dependency oracle locates fixture source')
            return
        end if
        call make_dir(wrapper_dir)
        call compile_fpm_command_fixture(wrapper, compiler, source_root, &
            compile_log, compile_exit)
        call assert(compile_exit == 0, 'native fpm argv counter compiles')
        if (compile_exit /= 0) return

        call get_environment_variable('PATH', length=path_length, status=path_status)
        if (path_status == 0) then
            allocate(character(len=path_length) :: prior_path)
            call get_environment_variable('PATH', prior_path, status=path_status)
        else
            prior_path = ''
        end if
        call set_env('FO_TEST_REAL_FPM', trim(real_fpm))
        call set_env('FO_TEST_FPM_LOG', trim(fpm_log))
        call set_env('PATH', trim(wrapper_dir)//':/usr/bin:/bin:'// &
            trim(prior_path))

        call fs_make_dir(trim(leafdir)//'/src')
        call fs_make_dir(trim(libdir)//'/src')
        call fs_make_dir(trim(appdir)//'/app')
        open (newunit=u, file=trim(leafdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "leafdep"'
        close (u)
        open (newunit=u, file=trim(leafdir)//'/src/leafmod.f90', &
            status='replace')
        write (u, '(a)') 'module leafmod'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function leaf_value()'
        write (u, '(a)') '    leaf_value = 2'
        write (u, '(a)') '  end function leaf_value'
        write (u, '(a)') 'end module leafmod'
        close (u)
        call commit_local_dependency(leafdir)

        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "deplib"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a,a,a)') 'leafdep = { git = "file://', &
            trim(leafdir), '" }'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/depmod.f90', status='replace')
        write (u, '(a)') 'module depmod'
        write (u, '(a)') '  use, intrinsic :: iso_c_binding, only: c_int'
        write (u, '(a)') '  use leafmod, only: leaf_value'
        write (u, '(a)') '  interface'
        write (u, '(a)') '    integer(c_int) function c_dep_value() &'
        write (u, '(a)') '        bind(C, name="dep_c_value")'
        write (u, '(a)') '      import c_int'
        write (u, '(a)') '    end function c_dep_value'
        write (u, '(a)') '  end interface'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function dep_value()'
        write (u, '(a)') '    dep_value = 9 + leaf_value() + c_dep_value()'
        write (u, '(a)') '  end function dep_value'
        write (u, '(a)') 'end module depmod'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/dep_c.c', status='replace')
        write (u, '(a)') 'int dep_c_value(void) { return 2; }'
        close (u)
        call commit_local_dependency(libdir)

        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "depapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a,a,a)') 'deplib = { git = "file://', trim(libdir), '" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  use depmod, only: dep_value'
        write (u, '(a)') '  print "(i0)", dep_value()'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(appdir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'native build fetches git dependencies without fpm compilation')

        inquire (file=trim(appdir)//'/build/dependencies/deplib/fpm.toml', &
            exist=exists)
        call assert(exists, 'direct git dependency is materialized')
        inquire (file=trim(appdir)//'/build/dependencies/leafdep/fpm.toml', &
            exist=exists)
        call assert(exists, 'transitive git dependency is materialized flat')
        inquire (file=trim(appdir)//'/build/fo/mod/depmod.mod', exist=exists)
        call assert(exists, 'git Fortran module is compiled by the native DAG')
        inquire (file=trim(appdir)//'/build/fo/mod/leafmod.mod', exist=exists)
        call assert(exists, 'transitive module is compiled by the native DAG')

        call count_file_lines(fpm_log, n_calls)
        call assert(n_calls == 0, 'git-only bootstrap invokes no FPM process')
        ! Native checkouts are materialized once. A marker written into each
        ! one must keep its device, inode and mtime through a warm build.
        marker_direct = trim(appdir)//'/build/dependencies/deplib/fo-marker'
        marker_leaf = trim(appdir)//'/build/dependencies/leafdep/fo-marker'
        call write_checkout_marker(marker_direct)
        call write_checkout_marker(marker_leaf)
        identity_direct = checkout_marker_identity(marker_direct)
        identity_leaf = checkout_marker_identity(marker_leaf)
        call assert(identity_direct /= 'missing' .and. &
            identity_leaf /= 'missing', 'cold build leaves a marker in each checkout')

        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'warm git dependency build remains current')
        call assert(checkout_marker_identity(marker_direct) == identity_direct, &
            'warm build performs no second materialization of deplib')
        call assert(checkout_marker_identity(marker_leaf) == identity_leaf, &
            'warm build performs no second materialization of leafdep')
        call count_file_lines(fpm_log, n_calls)
        call assert(n_calls == 0, 'warm git dependency build invokes no FPM process')

        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(appdir)//'/build/fo/bin/depapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '13', &
            'binary links nested Fortran and C dependency sources and prints 13')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
        call fs_remove_file(trim(compile_log))
        if (path_status == 0) then
            call set_env('PATH', trim(prior_path))
        else
            call set_env('PATH', '')
        end if
        call set_env('FO_TEST_REAL_FPM', '')
        call set_env('FO_TEST_FPM_LOG', '')
    end subroutine test_gfortran_bootstraps_git_dependency

    subroutine commit_local_dependency(dependency_dir)
        character(len=*), intent(in) :: dependency_dir

        call git_commit_fixture(trim(dependency_dir))
    end subroutine commit_local_dependency

    subroutine compile_fpm_command_fixture(executable, compiler, source_root, &
            log_file, exitcode)
        character(len=*), intent(in) :: executable, compiler, source_root
        character(len=*), intent(in) :: log_file
        integer, intent(out) :: exitcode

        character(len=512) :: source, arguments(3)

        source = trim(source_root)// &
            '/test-fixtures/fortran/fo_fpm_argv_counter.f90'
        arguments(1) = trim(source)
        arguments(2) = '-o'
        arguments(3) = trim(executable)
        call run_backend_argv(trim(compiler), arguments, log_file, exitcode)
    end subroutine compile_fpm_command_fixture

    subroutine test_gfortran_repairs_partial_git_dependency_artifacts()
        !! A nonempty fpm profile is not proof that every dependency module was
        !! built. Keep one leaf artifact but remove the public module consumed
        !! by the app; a fresh native build must recover from dependency source
        !! and produce a working executable.
        type(backend_t) :: b
        integer :: exitcode, u, ios
        character(len=512) :: base, libdir, appdir, log_file, outfile
        character(len=64) :: line
        character(len=512), allocatable :: found(:)
        integer :: n_found, k

        call make_tmp_path('fo_test_partial_gitdep', base)
        libdir = trim(base)//'/lib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_partial_gitdep', log_file)

        call make_dir(trim(libdir)//'/src')
        call make_dir(trim(appdir)//'/app')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "deplib"'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/dep_leaf.f90', status='replace')
        write (u, '(a)') 'module dep_leaf'
        write (u, '(a)') '  integer, parameter :: leaf_value = 12'
        write (u, '(a)') 'end module dep_leaf'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/dep_public.f90', status='replace')
        write (u, '(a)') 'module dep_public'
        write (u, '(a)') '  use dep_leaf, only: leaf_value'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function public_value()'
        write (u, '(a)') '    public_value = leaf_value + 1'
        write (u, '(a)') '  end function public_value'
        write (u, '(a)') 'end module dep_public'
        close (u)
        call git_commit_fixture(trim(libdir))

        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "depapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a,a,a)') 'deplib = { git = "file://', trim(libdir), '" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  use dep_public, only: public_value'
        write (u, '(a)') '  print "(i0)", public_value()'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(appdir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'two-module git dependency builds initially')
        call fs_collect_files(trim(appdir)//'/build', 'dep_public', '.mod', '', &
            found, n_found)
        call assert(n_found >= 1, 'built dep_public interface is found')
        if (n_found >= 1) call copy_file(trim(found(1)), &
            trim(base)//'/dep_public.mod.saved')

        ! Preserve dep_leaf in the fpm profile while deleting dep_public. The
        ! previous bootstrap heuristic saw the surviving object and skipped
        ! rebuilding, leaving the app with no dep_public.mod.
        call remove_tree(trim(appdir)//'/build/fo')
        call fs_collect_files(trim(appdir)//'/build', 'dep_public', '.mod', '', found, n_found)
        do k = 1, n_found
            call fs_remove_file(trim(found(k)))
        end do
        call fs_collect_files(trim(appdir)//'/build', 'dep_public', '.o', '', found, n_found)
        do k = 1, n_found
            call fs_remove_file(trim(found(k)))
        end do
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'native dependency DAG repairs a partial fpm artifact profile')

        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(appdir)//'/build/fo/bin/depapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '13', &
            'repaired git dependency preserves executable behaviour')

        ! A module interface without its implementation object also represents
        ! an incomplete fpm profile. Restore only the saved interface; the
        ! native DAG must compile the provider so public_value still links.
        call remove_tree(trim(appdir)//'/build/fo')
        call fs_collect_files(trim(appdir)//'/build', 'dep_leaf', '.mod', '', &
            found, n_found)
        do k = 1, n_found
            call copy_file(trim(base)//'/dep_public.mod.saved', &
                found(k)(:index(found(k), '/', back=.true.))//'dep_public.mod')
        end do
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'native dependency DAG repairs a missing provider object')
        call run_to_file(trim(appdir)//'/build/fo/bin/depapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '13', &
            'object-repaired git dependency preserves executable behaviour')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_repairs_partial_git_dependency_artifacts

    subroutine test_gfortran_worktree_path_dep_bootstraps_git_dependency()
        type(backend_t) :: b
        integer :: exitcode, ios, u
        character(len=512) :: base, primary, pathdep, gitdep, worktree
        character(len=512) :: log_file, outfile
        character(len=64) :: line

        call make_tmp_path('fo_test_worktree_bootstrap', base)
        primary = trim(base)//'/main/app'
        pathdep = trim(base)//'/worktrees/lib'
        gitdep = trim(base)//'/external'
        worktree = trim(base)//'/worktrees/x'
        call make_tmp_path('fo_backend_worktree_bootstrap', log_file)
        call make_external_git_dependency(gitdep)
        call make_transitive_path_dependency(pathdep, gitdep)
        call make_linked_worktree_app(primary, worktree)

        b = detect_backend(worktree)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'worktree path dependency bootstraps transitive git dependency')
        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(worktree)//'/build/fo/bin/worktree_app', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '21', &
            'worktree binary links and runs transitive git dependency')
        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_worktree_path_dep_bootstraps_git_dependency

    subroutine make_external_git_dependency(gitdep)
        character(len=*), intent(in) :: gitdep
        integer :: u

        call make_dir(trim(gitdep)//'/src')
        open (newunit=u, file=trim(gitdep)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "external"'
        close (u)
        open (newunit=u, file=trim(gitdep)//'/src/external_mod.f90', &
            status='replace')
        write (u, '(a)') 'module external_mod'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'integer function external_value()'
        write (u, '(a)') 'external_value = 13'
        write (u, '(a)') 'end function external_value'
        write (u, '(a)') 'end module external_mod'
        close (u)
        call git_commit_fixture(trim(gitdep))
    end subroutine make_external_git_dependency

    subroutine make_transitive_path_dependency(pathdep, gitdep)
        character(len=*), intent(in) :: pathdep, gitdep
        integer :: u

        call make_dir(trim(pathdep)//'/src')
        open (newunit=u, file=trim(pathdep)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "pathdep"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a,a,a)') 'external = { git = "file://', trim(gitdep), '" }'
        close (u)
        open (newunit=u, file=trim(pathdep)//'/src/pathdep_mod.f90', &
            status='replace')
        write (u, '(a)') 'module pathdep_mod'
        write (u, '(a)') 'use external_mod, only: external_value'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'integer function pathdep_value()'
        write (u, '(a)') 'pathdep_value = external_value() + 8'
        write (u, '(a)') 'end function pathdep_value'
        write (u, '(a)') 'end module pathdep_mod'
        close (u)
    end subroutine make_transitive_path_dependency

    subroutine make_linked_worktree_app(primary, worktree)
        character(len=*), intent(in) :: primary, worktree
        integer :: u

        call make_dir(trim(primary)//'/.git/worktrees/x')
        call make_dir(trim(worktree)//'/app')
        open (newunit=u, file=trim(primary)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "primary"'
        close (u)
        open (newunit=u, file=trim(worktree)//'/.git', status='replace')
        write (u, '(a)') 'gitdir: '//trim(primary)//'/.git/worktrees/x'
        close (u)
        open (newunit=u, file=trim(worktree)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "worktree_app"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'pathdep = { path = "../lib" }'
        close (u)
        open (newunit=u, file=trim(worktree)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') 'use pathdep_mod, only: pathdep_value'
        write (u, '(a)') 'print "(i0)", pathdep_value()'
        write (u, '(a)') 'end program main'
        close (u)
    end subroutine make_linked_worktree_app

    subroutine test_gfortran_dep_library_object_marker_not_dropped()
        !! Dependency library objects must link even when their fpm object
        !! basename carries an '_app_' or '_test_' substring - from the
        !! dependency's own name or from a library source file. Such objects
        !! (git dep 'grid_test_kit', file src/app_ops.f90) are real library
        !! objects, not fpm app/test objects, and must not be filtered out.
        type(backend_t) :: b
        integer :: exitcode, u, ios
        character(len=512) :: base, libdir, appdir, log_file, outfile
        character(len=64) :: line

        call make_tmp_path('fo_depmarker', base)
        libdir = trim(base)//'/lib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_depmarker', log_file)

        call fs_make_dir(trim(libdir)//'/src')
        call fs_make_dir(trim(appdir)//'/app')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "grid_test_kit"'
        close (u)
        ! Real procedures -> real link symbols; a dropped object is an
        ! undefined reference. core_mod exercises the '_test_' dep-name marker,
        ! app_ops the '_app_' source-file marker.
        open (newunit=u, file=trim(libdir)//'/src/core_mod.f90', status='replace')
        write (u, '(a)') 'module core_mod'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function core_value()'
        write (u, '(a)') '    core_value = 13'
        write (u, '(a)') '  end function core_value'
        write (u, '(a)') 'end module core_mod'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/app_ops.f90', status='replace')
        write (u, '(a)') 'module app_ops'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function app_value()'
        write (u, '(a)') '    app_value = 29'
        write (u, '(a)') '  end function app_value'
        write (u, '(a)') 'end module app_ops'
        close (u)
        call git_commit_fixture(trim(libdir))

        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "depapp"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a,a,a)') 'grid_test_kit = { git = "file://', trim(libdir), '" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/app/main.f90', status='replace')
        write (u, '(a)') 'program main'
        write (u, '(a)') '  use core_mod, only: core_value'
        write (u, '(a)') '  use app_ops, only: app_value'
        write (u, '(a)') '  print "(i0)", core_value() + app_value()'
        write (u, '(a)') 'end program main'
        close (u)

        b = detect_backend(appdir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'git-dep library objects with _app_/_test_ basenames link')

        outfile = trim(base)//'/out.txt'
        call run_to_file(trim(appdir)//'/build/fo/bin/depapp', trim(outfile))
        line = ''
        open (newunit=u, file=trim(outfile), status='old', iostat=ios)
        if (ios == 0) then
            read (u, '(a)', iostat=ios) line
            close (u)
        end if
        call assert(trim(adjustl(line)) == '42', &
            'binary links marker-named dep objects and runs')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_dep_library_object_marker_not_dropped

    subroutine test_gfortran_test_builds_dev_dependency()
        !! A project whose only dependency is a dev-dependency (test-drive style)
        !! must compile the dev-dep's module through fo's own DAG so `fo test`
        !! can build and link the test program. Before the fix, fo test never
        !! scanned dev-dep sources, so the dev-dep's .mod was missing and the
        !! test program failed to compile.
        type(backend_t) :: b
        integer :: exitcode, u
        character(len=512) :: base, libdir, appdir, log_file

        call make_tmp_path('fo_test_devdep', base)
        libdir = trim(base)//'/lib'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_devdep', log_file)

        call fs_make_dir(trim(libdir)//'/src')
        call fs_make_dir(trim(appdir)//'/src')
        call fs_make_dir(trim(appdir)//'/test')
        open (newunit=u, file=trim(libdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "devhelper"'
        close (u)
        open (newunit=u, file=trim(libdir)//'/src/devhelper.f90', &
            status='replace')
        write (u, '(a)') 'module devhelper'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') '  integer, parameter :: dev_value = 21'
        write (u, '(a)') 'end module devhelper'
        close (u)
        ! The dev-dependency's ordinary C object needs a symbol from the
        ! project's archive. It must precede that archive on the link line.
        open (newunit=u, file=trim(libdir)//'/src/bridge.c', status='replace')
        write (u, '(a)') 'int project_answer(void);'
        write (u, '(a)') 'int dev_answer(void) { return project_answer(); }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/src/project_library.f90', status='replace')
        write (u, '(a)') 'module project_library'
        write (u, '(a)') 'use, intrinsic :: iso_c_binding, only: c_int'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'function project_answer() bind(C) result(value)'
        write (u, '(a)') 'integer(c_int) :: value'
        write (u, '(a)') 'value = 42_c_int'
        write (u, '(a)') 'end function'
        write (u, '(a)') 'end module'
        close (u)
        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "devapp"'
        write (u, '(a)') '[dev-dependencies]'
        write (u, '(a)') 'devhelper = { path = "../lib" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/test/check.f90', status='replace')
        write (u, '(a)') 'program check'
        write (u, '(a)') '  use devhelper, only: dev_value'
        write (u, '(a)') '  use, intrinsic :: iso_c_binding, only: c_int'
        write (u, '(a)') '  implicit none'
        write (u, '(a)') '  interface'
        write (u, '(a)') '    function dev_answer() bind(C) result(value)'
        write (u, '(a)') '      import c_int'
        write (u, '(a)') '      integer(c_int) :: value'
        write (u, '(a)') '    end function'
        write (u, '(a)') '  end interface'
        write (u, '(a)') '  if (dev_value /= 21) stop 1'
        write (u, '(a)') '  if (dev_answer() /= 42_c_int) stop 2'
        write (u, '(a)') 'end program check'
        close (u)

        b = detect_backend(appdir)
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'fo test compiles+links a dev-dependency module')

        call remove_tree(base)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_test_builds_dev_dependency

    subroutine test_gfortran_bootstraps_git_dev_dependency_closure()
        !! A named test must compile and link a Git dev-dependency's path
        !! closure, including Fortran and C sources, and invalidate its warm
        !! result when a transitive source changes.
        type(backend_t) :: b
        integer :: exitcode, u, ios, path_status, path_length, n_calls
        character(len=512) :: base, leafdir, gitdir, appdir, log_file
        character(len=512) :: marker
        character(len=80) :: cold_identity
        character(len=512) :: compiler, real_fpm, wrapper_dir, fpm_log
        character(len=512) :: wrapper, compile_log, source_root
        character(:), allocatable :: prior_path
        character(len=64) :: line
        logical :: compiler_found, fpm_found, fpm_exists

        call make_tmp_path('fo_test_git_devdep', base)
        leafdir = trim(base)//'/leaf'
        gitdir = trim(base)//'/gitdev'
        appdir = trim(base)//'/app'
        call make_tmp_path('fo_backend_git_devdep', log_file)
        wrapper_dir = trim(base)//'/bin'
        fpm_log = trim(base)//'/fpm.log'
        wrapper = trim(wrapper_dir)//'/fpm'
        compile_log = trim(base)//'/fpm-compile.log'

        call fs_find_executable('gfortran', compiler, compiler_found)
        call get_environment_variable('FO_TEST_FPM_EXECUTABLE', real_fpm, &
            status=path_status)
        fpm_found = path_status == 0 .and. len_trim(real_fpm) > 0
        if (fpm_found) then
            inquire (file=trim(real_fpm), exist=fpm_exists)
            fpm_found = fpm_exists
        else
            call fs_find_executable('fpm', real_fpm, fpm_found)
        end if
        call assert(compiler_found .and. fpm_found, &
            'Git dev-dependency oracle has compiler and pinned FPM')
        if (.not. compiler_found .or. .not. fpm_found) return
        call process_getcwd(source_root, ios)
        call assert(ios == 0, 'Git dev-dependency oracle locates fixture source')
        if (ios /= 0) return
        call make_dir(wrapper_dir)
        call compile_fpm_command_fixture(wrapper, compiler, source_root, &
            compile_log, exitcode)
        call assert(exitcode == 0, 'Git dev-dependency FPM argv fixture compiles')
        if (exitcode /= 0) return
        call get_environment_variable('PATH', length=path_length, status=path_status)
        if (path_status == 0) then
            allocate(character(len=path_length) :: prior_path)
            call get_environment_variable('PATH', prior_path, status=path_status)
        else
            prior_path = ''
        end if
        call set_env('FO_TEST_REAL_FPM', trim(real_fpm))
        call set_env('FO_TEST_FPM_LOG', trim(fpm_log))
        call set_env('PATH', trim(wrapper_dir)//':/usr/bin:/bin:'// &
            trim(prior_path))

        call make_dir(trim(leafdir)//'/src')
        call make_dir(trim(gitdir)//'/src')
        call make_dir(trim(appdir)//'/test')
        ! fpm update --fetch-only needs a library or executable package; a
        ! test-only manifest does not cause it to fetch its dev dependencies.
        call make_dir(trim(appdir)//'/src')
        open (newunit=u, file=trim(appdir)//'/src/app_marker.f90', &
            status='replace')
        write (u, '(a)') 'module app_marker'
        write (u, '(a)') 'end module app_marker'
        close (u)
        open (newunit=u, file=trim(leafdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "leafpath"'
        close (u)
        open (newunit=u, file=trim(leafdir)//'/src/leaf.f90', status='replace')
        write (u, '(a)') 'module leaf'
        write (u, '(a)') '  use iso_c_binding, only: c_int'
        write (u, '(a)') '  interface'
        write (u, '(a)') '    integer(c_int) function c_leaf() bind(C)'
        write (u, '(a)') '      import c_int'
        write (u, '(a)') '    end function c_leaf'
        write (u, '(a)') '  end interface'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function leaf_value()'
        write (u, '(a)') '    leaf_value = 20 + c_leaf()'
        write (u, '(a)') '  end function leaf_value'
        write (u, '(a)') 'end module leaf'
        close (u)
        open (newunit=u, file=trim(leafdir)//'/src/leaf_c.c', status='replace')
        write (u, '(a)') 'int c_leaf(void) { return 1; }'
        close (u)

        open (newunit=u, file=trim(gitdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "gitdev"'
        write (u, '(a)') '[dependencies]'
        write (u, '(a)') 'leafpath = { path = "../../../../leaf" }'
        close (u)
        open (newunit=u, file=trim(gitdir)//'/src/dev.f90', status='replace')
        write (u, '(a)') 'module dev'
        write (u, '(a)') '  use leaf, only: leaf_value'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function dev_value()'
        write (u, '(a)') '    dev_value = leaf_value()'
        write (u, '(a)') '  end function dev_value'
        write (u, '(a)') 'end module dev'
        close (u)
        call commit_local_dependency(gitdir)

        open (newunit=u, file=trim(appdir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "gitdevapp"'
        write (u, '(a)') '[dev-dependencies]'
        write (u, '(a,a,a)') 'gitdev = { git = "file://', &
            trim(gitdir), '" }'
        close (u)
        open (newunit=u, file=trim(appdir)//'/test/check.f90', status='replace')
        write (u, '(a)') 'program check'
        write (u, '(a)') '  use dev, only: dev_value'
        write (u, '(a)') '  integer :: value'
        write (u, '(a)') '  value = dev_value()'
        write (u, '(a)') '  open(20,file="observed.txt",status="replace")'
        write (u, '(a)') '  write(20,"(i0)") value'
        write (u, '(a)') '  close(20)'
        write (u, '(a)') '  if (value < 1) stop 1'
        write (u, '(a)') 'end program check'
        close (u)

        b = detect_backend(appdir)
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, &
            'named test builds Git dev, transitive path Fortran and C sources')
        call read_first_line(trim(appdir)//'/observed.txt', line, ios)
        call assert(ios == 0 .and. trim(line) == '21', &
            'named test observes linked transitive Fortran and C result')
        call count_file_lines(fpm_log, n_calls)
        call assert(n_calls == 0, 'cold Git dev bootstrap invokes no FPM process')
        marker = trim(appdir)//'/build/dependencies/gitdev/fo-marker'
        call write_checkout_marker(marker)
        cold_identity = checkout_marker_identity(marker)
        call assert(cold_identity /= 'missing', &
            'cold build leaves a marker in the Git dev checkout')

        open (newunit=u, file=trim(leafdir)//'/src/leaf.f90', status='replace')
        write (u, '(a)') 'module leaf'
        write (u, '(a)') '  use iso_c_binding, only: c_int'
        write (u, '(a)') '  interface'
        write (u, '(a)') '    integer(c_int) function c_leaf() bind(C)'
        write (u, '(a)') '      import c_int'
        write (u, '(a)') '    end function c_leaf'
        write (u, '(a)') '  end interface'
        write (u, '(a)') 'contains'
        write (u, '(a)') '  integer function leaf_value()'
        write (u, '(a)') '    leaf_value = 30 + c_leaf()'
        write (u, '(a)') '  end function leaf_value'
        write (u, '(a)') 'end module leaf'
        close (u)
        open (newunit=u, file=trim(leafdir)//'/src/leaf_c.c', status='replace')
        write (u, '(a)') 'int c_leaf(void) { return 2; }'
        close (u)
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'warm named test refreshes changed dev closure')
        call read_first_line(trim(appdir)//'/observed.txt', line, ios)
        call assert(ios == 0 .and. trim(line) == '32', &
            'warm test output reflects changed transitive Fortran and C sources')
        call count_file_lines(fpm_log, n_calls)
        call assert(n_calls == 0, 'warm dev source edit invokes no FPM process')
        call assert(checkout_marker_identity(marker) == cold_identity, &
            'warm dev source edit does not refetch checkout')

        call fs_remove_file(trim(leafdir)//'/fpm.toml')
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode /= 0, &
            'malformed transitive dependency cannot produce a current test pass')
        call remove_tree(base)
        call fs_remove_file(trim(log_file))
        call fs_remove_file(trim(compile_log))
        call set_env('PATH', trim(prior_path))
    end subroutine test_gfortran_bootstraps_git_dev_dependency_closure

    subroutine read_first_line(path, value, ios)
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: value
        integer, intent(out) :: ios
        integer :: u

        value = ''
        open (newunit=u, file=trim(path), status='old', iostat=ios)
        if (ios /= 0) return
        read (u, '(a)', iostat=ios) value
        close (u)
    end subroutine read_first_line

    subroutine count_file_lines(path, n_lines)
        character(len=*), intent(in) :: path
        integer, intent(out) :: n_lines
        character(len=512) :: line
        integer :: u, ios

        n_lines = 0
        open (newunit=u, file=trim(path), status='old', iostat=ios)
        if (ios /= 0) return
        do
            read (u, '(a)', iostat=ios) line
            if (ios /= 0) exit
            n_lines = n_lines + 1
        end do
        close (u)
    end subroutine count_file_lines

    subroutine write_checkout_marker(path)
        !! Mark a materialized Git checkout. A re-fetch replaces its tree, so
        !! the marker is then missing or has a new identity.
        character(len=*), intent(in) :: path
        integer :: u

        open (newunit=u, file=trim(path), status='replace')
        write (u, '(a)') 'fo checkout marker'
        close (u)
    end subroutine write_checkout_marker

    function checkout_marker_identity(path) result(identity)
        !! Device, inode and mtime of a checkout marker, or 'missing'.
        character(len=*), intent(in) :: path
        character(len=80) :: identity
        integer(c_long_long) :: device, inode, mtime_ns, bytes
        logical :: id_ok, stat_ok

        call fs_identity(trim(path), device, inode, id_ok)
        call fs_stat(trim(path), mtime_ns, bytes, stat_ok)
        identity = 'missing'
        if (id_ok .and. stat_ok) then
            write (identity, '(3(i0,1x))') device, inode, mtime_ns
        end if
    end function checkout_marker_identity

    subroutine object_defining_symbol(dir, symbol, path)
        !! Identify the compiled provider by its exported fixture symbol, without
        !! depending on backend object filenames. Mach-O adds a leading underscore.
        character(len=*), intent(in) :: dir, symbol
        character(len=*), intent(out) :: path
        character(len=512) :: symbols, candidate, line, name
        character(len=512), allocatable :: objects(:)
        character(len=1) :: kind
        integer :: v, k, n_objects, ios, stat, matches
        logical :: defines_symbol

        path = ''
        matches = 0
        call make_tmp_path('fo_object_symbols', symbols)
        allocate (objects(4096))
        call fs_collect_files(trim(dir), '', '.o', '', objects, n_objects, ierr=stat)
        if (stat == 0) then
            do k = 1, n_objects
                candidate = objects(k)
                call run_backend_argv('nm', &
                    [character(len=512) :: '-P', '-g', candidate], &
                    symbols, stat)
                if (stat /= 0) exit
                defines_symbol = .false.
                open (newunit=v, file=trim(symbols), status='old', iostat=ios)
                if (ios /= 0) then
                    stat = ios
                    exit
                end if
                do
                    read (v, '(a)', iostat=ios) line
                    if (ios /= 0) exit
                    read (line, *, iostat=ios) name, kind
                    if (ios /= 0) cycle
                    if (kind /= 'T') cycle
                    if (name == symbol .or. name == '_'//symbol) &
                        defines_symbol = .true.
                end do
                close (v)
                if (defines_symbol) then
                    matches = matches + 1
                    path = candidate
                end if
            end do
        end if
        call assert(matches == 1 .and. stat == 0, &
            'one compiled object defines '//symbol)
        if (matches /= 1 .or. stat /= 0) path = ''
        call fs_remove_file(trim(symbols))
    end subroutine object_defining_symbol

    integer(c_long_long) function file_mtime(path) result(t)
        !! Nanosecond-resolution artifact mtime; zero if missing.
        character(len=*), intent(in) :: path
        integer(c_long_long) :: bytes
        logical :: ok

        t = 0
        if (len_trim(path) == 0) return
        call fs_stat(trim(path), t, bytes, ok)
        if (.not. ok) t = 0
    end function file_mtime

    subroutine make_helper_module_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/src')
        call make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_helper_modules"'
        close (u)

        ! Library module with a test_ name prefix: it is a library source, not a
        ! test, and must end up in the linked library.
        open (newunit=u, file=trim(project_dir)//'/src/test_lib_helpers.f90', &
            status='replace')
        write (u, '(a)') 'module test_lib_helpers'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'function lib_answer() result(r)'
        write (u, '(a)') 'integer :: r'
        write (u, '(a)') 'r = 42'
        write (u, '(a)') 'end function lib_answer'
        write (u, '(a)') 'end module test_lib_helpers'
        close (u)

        ! Module-only helper file under test/ (not a program).
        open (newunit=u, file=trim(project_dir)//'/test/test_support.f90', &
            status='replace')
        write (u, '(a)') 'module test_support'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'function support_value() result(r)'
        write (u, '(a)') 'integer :: r'
        write (u, '(a)') 'r = 1'
        write (u, '(a)') 'end function support_value'
        write (u, '(a)') 'end module test_support'
        close (u)

        ! Test program using both the helper module and the test_ library module.
        open (newunit=u, file=trim(project_dir)//'/test/test_uses_helpers.f90', &
            status='replace')
        write (u, '(a)') 'program test_uses_helpers'
        write (u, '(a)') 'use test_support, only: support_value'
        write (u, '(a)') 'use test_lib_helpers, only: lib_answer'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'if (support_value() + lib_answer() /= 43) stop 1'
        write (u, '(a)') 'end program test_uses_helpers'
        close (u)
    end subroutine make_helper_module_project

    subroutine make_two_module_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/src')
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_two_module"'
        close (u)
        call write_lib_private_body(project_dir, 1)
        open (newunit=u, file=trim(project_dir)//'/src/consumer.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module consumer'
        write (u, '(a)') 'use lib, only: value'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine call_value(x)'
        write (u, '(a)') 'integer, intent(out) :: x'
        write (u, '(a)') 'x = 1'
        write (u, '(a)') 'end subroutine call_value'
        write (u, '(a)') 'end module consumer'
        close (u)
    end subroutine make_two_module_project

    subroutine write_lib_private_body(project_dir, value)
        character(len=*), intent(in) :: project_dir
        integer, intent(in) :: value
        integer :: u

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'integer function value()'
        write (u, '(a,i0)') 'value = ', value
        write (u, '(a)') 'end function value'
        write (u, '(a)') 'end module lib'
        close (u)
    end subroutine write_lib_private_body

    subroutine write_lib_interface(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'integer function value(scale)'
        write (u, '(a)') 'integer, intent(in) :: scale'
        write (u, '(a)') 'value = scale'
        write (u, '(a)') 'end function value'
        write (u, '(a)') 'end module lib'
        close (u)
    end subroutine write_lib_interface

    subroutine test_fpm_path_with_spaces()
        type(backend_t) :: b
        integer :: exitcode
        character(len=512) :: base_dir, project_dir, log_file

        call make_tmp_path('fo_test_fpm_spaces', base_dir)
        project_dir = trim(base_dir)//' path with spaces'
        call make_tmp_path('fo_backend_fpm_spaces', log_file)
        call make_simple_fpm_project(project_dir)

        b = detect_backend(project_dir)
        call backend_build(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'native build handles project path with spaces')
        call backend_test(b, exitcode, log_file=log_file)
        call assert(exitcode == 0, 'native test handles project path with spaces')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_fpm_path_with_spaces

    subroutine test_gfortran_rejects_compile_errors()
        integer :: exitcode, n_first, u
        character(len=512) :: project_dir, log_file

        call make_tmp_path('fo_test_compile_error', project_dir)
        call make_tmp_path('fo_backend_compile_error', log_file)
        call fs_make_dir(trim(project_dir)//'/src')
        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_compile_error"'
        close (u)
        open (newunit=u, file=trim(project_dir)//'/src/bad.f90', status='replace')
        write (u, '(a)') 'module bad'
        write (u, '(a)') 'integer :: value ='
        write (u, '(a)') 'end module bad'
        close (u)

        call gfortran_build(project_dir, log_file, exitcode, n_first)
        call assert(exitcode /= 0, 'gfortran build fails on bad source')
        call assert(file_contains(log_file, &
            'failed source: '//trim(project_dir)//'/src/bad.f90'), &
            'unparseable source reaches the compiler')

        call remove_tree(project_dir)
        call fs_remove_file(trim(log_file))
    end subroutine test_gfortran_rejects_compile_errors

    subroutine make_slow_fpm_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call fs_remove_tree(trim(project_dir))
        call fs_make_dir(trim(project_dir)//'/src')
        call fs_make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_test_slow_fpm"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', &
            status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_fast.f90', &
            status='replace')
        write (u, '(a)') 'program test_fast'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'end program test_fast'
        close (u)

        open (newunit=u, file=trim(project_dir)// &
            '/test/test_kernel_slow.f90', status='replace')
        write (u, '(a)') 'program test_kernel_slow'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'stop 1'
        write (u, '(a)') 'end program test_kernel_slow'
        close (u)
    end subroutine make_slow_fpm_project

    subroutine make_named_fpm_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/src')
        call make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_test_named_fpm"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', &
            status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_a.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'program test_a'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'print *, "selected test ran"'
        write (u, '(a)') 'end program test_a'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_unselected.f90', &
            status='replace')
        write (u, '(a)') '! fixture '//trim(project_dir)
        write (u, '(a)') 'program test_unselected'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'stop 1'
        write (u, '(a)') 'end program test_unselected'
        close (u)
    end subroutine make_named_fpm_project

    subroutine make_simple_fpm_project(project_dir)
        character(len=*), intent(in) :: project_dir
        integer :: u

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/src')
        call make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_test_spaces"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', &
            status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/test/test_fast.f90', &
            status='replace')
        write (u, '(a)') 'program test_fast'
        write (u, '(a)') 'use lib, only: noop'
        write (u, '(a)') 'call noop()'
        write (u, '(a)') 'end program test_fast'
        close (u)
    end subroutine make_simple_fpm_project

    subroutine make_many_test_fpm_project(project_dir, n_tests)
        character(len=*), intent(in) :: project_dir
        integer, intent(in) :: n_tests
        integer :: u, i
        character(len=32) :: name

        call remove_tree(project_dir)
        call make_dir(trim(project_dir)//'/src')
        call make_dir(trim(project_dir)//'/test')

        open (newunit=u, file=trim(project_dir)//'/fpm.toml', status='replace')
        write (u, '(a)') 'name = "fo_test_parallel_fpm"'
        close (u)

        open (newunit=u, file=trim(project_dir)//'/src/lib.f90', &
            status='replace')
        write (u, '(a)') 'module lib'
        write (u, '(a)') 'implicit none'
        write (u, '(a)') 'contains'
        write (u, '(a)') 'subroutine noop()'
        write (u, '(a)') 'end subroutine noop'
        write (u, '(a)') 'end module lib'
        close (u)

        do i = 1, n_tests
            write (name, '(a,i0)') 'test_', i
            open (newunit=u, file=trim(project_dir)//'/test/'//trim(name)//'.f90', &
                status='replace')
            write (u, '(a)') '! fixture '//trim(project_dir)
            write (u, '(a)') 'program '//trim(name)
            write (u, '(a)') 'use lib, only: noop'
            write (u, '(a)') 'call noop()'
            write (u, '(a)') 'end program '//trim(name)
            close (u)
        end do
    end subroutine make_many_test_fpm_project

    logical function file_contains(path, needle)
        character(len=*), intent(in) :: path, needle

        character(len=512) :: line
        integer :: u, iostat

        file_contains = .false.
        open (newunit=u, file=path, status='old', iostat=iostat)
        if (iostat /= 0) return

        do
            read (u, '(a)', iostat=iostat) line
            if (iostat /= 0) exit
            if (index(line, trim(needle)) > 0) then
                file_contains = .true.
                exit
            end if
        end do
        close (u)
    end function file_contains

    logical function file_exists(path)
        character(len=*), intent(in) :: path

        inquire (file=trim(path), exist=file_exists)
    end function file_exists

    subroutine make_tmp_path(prefix, path)
        character(len=*), intent(in) :: prefix
        character(len=*), intent(out) :: path

        integer :: count, status
        integer, save :: serial = 0
        character(len=512) :: tmpdir

        serial = serial + 1
        call system_clock(count)
        tmpdir = ''
        call get_environment_variable('TMPDIR', tmpdir, status=status)
        if (status == -1) error stop 'TMPDIR exceeds backend fixture buffer'
        if (status /= 0 .or. len_trim(tmpdir) == 0) tmpdir = '/var/tmp'
        ! Include the pid so parallel test_backend* processes never collide.
        write (path, '(a,a,a,a,i0,a,i0,a,i0)') trim(tmpdir), '/', &
            trim(prefix), '-', process_getpid(), '-', count, '-', serial
    end subroutine make_tmp_path

    subroutine test_backend_tmpdir()
        character(len=512) :: tmpdir, base_tmpdir, old_tmpdir, executable
        character(len=512) :: path, other_path, fallback_path
        character(len=512) :: first_file, second_file, first_path, second_path
        integer :: exitcode, status, ios
        logical :: exists

        old_tmpdir = ''
        call get_environment_variable('TMPDIR', old_tmpdir, status=status)
        if (status == -1) error stop 'TMPDIR exceeds backend fixture buffer'
        base_tmpdir = old_tmpdir
        if (status /= 0 .or. len_trim(base_tmpdir) == 0) &
            base_tmpdir = '/var/tmp'
        write (tmpdir, '(a,a,i0)') trim(base_tmpdir), &
            '/fo_backend_tmpdir-', process_getpid()
        call remove_tree(trim(tmpdir))
        call make_dir(trim(tmpdir))
        call set_env('TMPDIR', '')
        call make_tmp_path('fo_tmpdir_fallback', fallback_path)
        call assert(index(trim(fallback_path), '/var/tmp/') == 1, &
            'unset TMPDIR falls back to /var/tmp')
        call set_env('TMPDIR', trim(tmpdir))
        call make_tmp_path('fo_tmpdir_fixture', path)
        call make_tmp_path('fo_tmpdir_fixture', other_path)
        call assert(index(trim(path), trim(tmpdir)//'/') == 1, &
            'backend scratch path uses the private TMPDIR')
        call assert(trim(path) /= trim(other_path), &
            'two backend scratch paths in one process are distinct')
        call make_dir(trim(path))
        inquire (file=trim(path), exist=exists)
        call assert(exists, 'backend scratch directory is created in TMPDIR')
        call remove_tree(trim(path))
        inquire (file=trim(path), exist=exists)
        call assert(.not. exists, 'backend scratch directory is removed normally')

        call get_command_argument(0, executable)
        first_file = trim(tmpdir)//'/first-path'
        second_file = trim(tmpdir)//'/second-path'
        call run_parallel_tmpdir_children(trim(executable), trim(tmpdir), &
            trim(first_file), trim(second_file), exitcode)
        call assert(exitcode == 0, 'parallel backend fixture processes complete')
        call read_first_line(first_file, first_path, ios)
        call assert(ios == 0, 'first parallel process reports its scratch path')
        call read_first_line(second_file, second_path, ios)
        call assert(ios == 0, 'second parallel process reports its scratch path')
        call assert(index(trim(first_path), trim(tmpdir)//'/') == 1 .and. &
            index(trim(second_path), trim(tmpdir)//'/') == 1 .and. &
            trim(first_path) /= trim(second_path), &
            'parallel backend processes get distinct paths under private TMPDIR')
        call assert(fs_dir_entry_count(trim(tmpdir)) == 2, &
            'parallel backend fixture processes leave no cache scratch')
        call set_env('TMPDIR', trim(old_tmpdir))
        call remove_tree(trim(tmpdir))
    end subroutine test_backend_tmpdir

    subroutine emit_backend_tmp_path()
        character(len=512) :: path, target_file
        integer :: u

        call make_tmp_path('fo_tmpdir_child', path)
        call get_environment_variable('FO_BACKEND_CHILD_OUT', target_file)
        open (newunit=u, file=trim(target_file), status='replace')
        write (u, '(a)') trim(path)
        close (u)
        call cleanup_backend_cache()
    end subroutine emit_backend_tmp_path

    subroutine make_dir(path)
        character(len=*), intent(in) :: path

        call fs_make_dir(trim(path))
    end subroutine make_dir

    subroutine remove_tree(path)
        character(len=*), intent(in) :: path

        call fs_remove_tree(trim(path))
    end subroutine remove_tree

    subroutine run_to_file(exe, out_file)
        !! Run one program with no arguments, capturing its output in out_file.
        character(len=*), intent(in) :: exe, out_file
        character(len=1) :: no_arguments(0)
        integer :: exitcode

        call run_backend_argv(exe, no_arguments, out_file, exitcode)
    end subroutine run_to_file

    subroutine copy_file(source, target)
        character(len=*), intent(in) :: source, target

        call assert(fs_copy_exec(source, target) == 0, 'copy fixture file '// &
            trim(source))
    end subroutine copy_file

    subroutine git_commit_fixture(dir)
        !! Initialize dir as a git repository and commit fpm.toml and src.
        character(len=*), intent(in) :: dir
        integer :: exitcode

        call run_git(dir, [character(len=16) :: 'init', '-q'], exitcode)
        call assert(exitcode == 0, 'git init fixture repository')
        call run_git(dir, [character(len=16) :: 'add', 'fpm.toml', 'src'], exitcode)
        call assert(exitcode == 0, 'git add fixture files')
        call run_git(dir, [character(len=16) :: 'commit', '-q', '-m', 'init'], exitcode)
        call assert(exitcode == 0, 'git commit fixture repository')
    end subroutine git_commit_fixture

    subroutine run_parallel_tmpdir_children(executable, tmpdir, first_file, &
            second_file, exitcode)
        !! Start two tmpdir-child processes concurrently under TMPDIR=tmpdir.
        character(len=*), intent(in) :: executable, tmpdir, first_file, second_file
        integer, intent(out) :: exitcode
        type(string_list_t) :: command, first_environment, second_environment
        integer :: pids(2), codes(2), attempt
        logical :: done(2)

        call list_add(command, executable)
        call list_add(command, 'tmpdir-child')
        call list_add(first_environment, 'TMPDIR='//tmpdir)
        call list_add(first_environment, 'FO_BACKEND_CHILD_OUT='//first_file)
        call list_add(second_environment, 'TMPDIR='//tmpdir)
        call list_add(second_environment, 'FO_BACKEND_CHILD_OUT='//second_file)
        call spawn_process(command, '.', pids(1), first_environment)
        call spawn_process(command, '.', pids(2), second_environment)
        done = .false.
        codes = 1
        do attempt = 1, 3000
            if (.not. done(1)) call poll_process(pids(1), codes(1))
            if (.not. done(2)) call poll_process(pids(2), codes(2))
            done = codes /= 999
            if (all(done)) exit
            call sleep_ms(20)
        end do
        exitcode = 0
        if (.not. all(done) .or. any(codes /= 0)) exitcode = 1
    end subroutine run_parallel_tmpdir_children
