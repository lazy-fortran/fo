program test_input_tree
    !! Lists and copies of input folders: what they leave out, where links may
    !! lead, and that a file exchanged in the meantime is noticed.
    use, intrinsic :: iso_fortran_env, only: int64
    use fo_test_harness, only: assert_true, assert_equal_string, assert_equal_integer, &
        finish_assertions, make_scratch, make_directory, write_text, read_text
    use fo_gremlin_paths, only: STATE_OK, STATE_BUSY
    use fo_input_tree
    use fortstd_status, only: status_t
    use fortstd_system, only: file_t, file_info_t, file_close, file_info, &
        file_set_permissions, file_remove, link_create
    implicit none

    character(len=:), allocatable :: scratch, root
    type(status_t) :: status

    call make_scratch('fo-input-tree', scratch)
    root = scratch//'/tree'
    call fill()
    call check_rules()
    call check_links()
    call check_system_headers()
    call check_copy()
    call check_open()
    call check_missing()
    call finish_assertions()

contains

    subroutine fill()
        call make_directory(root//'/src/build')
        call make_directory(root//'/src/.cache')
        call make_directory(root//'/build')
        call make_directory(root//'/log')
        call make_directory(root//'/.git')
        call make_directory(root//'/.fo-cmake')
        call make_directory(root//'/other')
        call write_text(root//'/src/a.f90', 'a')
        call write_text(root//'/src.txt', 's')
        call write_text(root//'/src/build/b.f90', 'b')
        call write_text(root//'/build/c.f90', 'c')
        call write_text(root//'/other/CMakeCache.txt', '')
        call write_text(root//'/other/d.f90', 'd')
    end subroutine fill

    subroutine check_rules()
        call check_list(TREE_FOLDER, '.fo-cmake build build/c.f90 log other '// &
            'other/CMakeCache.txt other/d.f90 src src/.cache src/a.f90 src/build '// &
            'src/build/b.f90 src.txt', 'part of a project')
        call check_list(TREE_SOURCES, '.fo-cmake log other '// &
            'other/CMakeCache.txt other/d.f90 src src/.cache src/a.f90 src/build '// &
            'src/build/b.f90 src.txt', 'sources')
        call check_list(TREE_PROJECT, '.fo-cmake other other/CMakeCache.txt '// &
            'other/d.f90 src src/a.f90 src/build src/build/b.f90 src.txt', 'project')
        call check_list(TREE_PART, '.fo-cmake build build/c.f90 log other '// &
            'other/CMakeCache.txt other/d.f90 src src/a.f90 src/build '// &
            'src/build/b.f90 src.txt', 'part without caches')
        call check_list(TREE_CMAKE, 'other src src/a.f90 src/build '// &
            'src/build/b.f90 src.txt', 'CMake')
        call check_list(TREE_CMAKE, 'other src.txt', 'CMake without a folder', 'src')
    end subroutine check_rules

    subroutine check_list(rule, expected, what, except)
        integer, intent(in) :: rule
        character(len=*), intent(in) :: expected, what
        character(len=*), intent(in), optional :: except
        type(input_tree_t) :: tree
        character(len=:), allocatable :: found
        integer :: code, i

        call tree_list(root, rule, tree, code, except)
        call assert_equal_integer(code, STATE_OK, what//' can be listed')
        found = ''
        do i = 1, tree%paths%n
            if (i > 1) found = found//' '
            found = found//tree%paths%items(i)%s
        end do
        call assert_equal_string(found, expected, 'list of '//what)
    end subroutine check_list

    subroutine check_links()
        call check_link('src/a.f90', .true., 'to a file')
        call check_link('src/../src//./a.f90', .true., 'to a file by a detour')
        call check_link('src', .false., 'to a folder')
        call check_link('nothing', .false., 'to nothing')
        call check_link('build/c.f90', .false., 'into a folder that is left out')
        call check_link('../outside', .false., 'out of the tree')
        call check_link(scratch//'/outside', .false., 'by an absolute path')
        call check_link('link', .false., 'to itself')
        call link_create('src', root//'/way', status)
        call check_link('way/a.f90', .false., 'through a link to a folder')
        call file_remove(root//'/way', status)
    end subroutine check_links

    subroutine check_link(target, allowed, what)
        character(len=*), intent(in) :: target, what
        logical, intent(in) :: allowed
        type(input_tree_t) :: tree
        integer :: code, i, found

        call write_text(scratch//'/outside', 'o')
        call link_create(target, root//'/link', status)
        call assert_true(status%ok(), 'link '//what)
        call tree_list(root, TREE_PROJECT, tree, code)
        call assert_true((code == STATE_OK) .eqv. allowed, 'a project has no link '//what)
        ! CMake tells later which files it uses, so the link is only ignored.
        call tree_list(root, TREE_CMAKE, tree, code)
        call assert_equal_integer(code, STATE_OK, 'CMake lists the rest with a link '//what)
        found = 0
        do i = 1, tree%paths%n
            if (tree%paths%items(i)%s == 'link') found = i
        end do
        call assert_true((found > 0) .eqv. allowed, 'CMake uses no link '//what)
        if (found > 0) call assert_equal_string(tree%targets%items(found)%s, target, &
            'the link keeps its text')
        call file_remove(root//'/link', status)
    end subroutine check_link

    subroutine check_system_headers()
        type(input_tree_t) :: tree
        character(len=:), allocatable :: headers
        integer :: code

        headers = scratch//'/headers'
        call make_directory(headers//'/real')
        call write_text(headers//'/real/x.h', 'x')
        call link_create('real', headers//'/alias', status)
        call link_create('nothing', headers//'/broken', status)
        call tree_list(headers, TREE_SYSTEM, tree, code)
        call assert_equal_integer(code, STATE_OK, 'system headers can be listed')
        call assert_equal_integer(tree%paths%n, 4, &
            'links in system headers are followed, broken ones are ignored')
        call link_create('..', headers//'/real/up', status)
        call tree_list(headers, TREE_SYSTEM, tree, code)
        call assert_true(code /= STATE_OK, 'a link to a folder above is an error')
    end subroutine check_system_headers

    subroutine check_copy()
        type(file_info_t) :: info
        character(len=:), allocatable :: from, to
        logical :: shared
        integer :: code

        from = scratch//'/from'
        to = scratch//'/new/to'
        call write_text(from, 'one')
        call file_set_permissions(from, int(o'750'), status)
        call input_copy(from, to, .false., code)
        call assert_equal_integer(code, STATE_OK, 'a file is copied into a new folder')
        call file_info(to, info, status)
        call assert_equal_integer(info%permissions, int(o'550'), 'nobody may write the copy')
        call input_copy(from, to, .false., code)
        call assert_true(code /= STATE_OK, 'a copy replaces no file')
        call file_set_permissions(from, int(o'550'), status)
        call input_copy(from, scratch//'/to2', .true., code)
        call file_info(scratch//'/to2', info, status)
        call assert_equal_integer(info%permissions, int(o'750'), 'the owner may write the copy')

        call file_set_permissions(from, int(o'640'), status)
        call file_info(from, info, status)
        call input_copy_unchanged(from, scratch//'/to3', info, .true., shared, code)
        call assert_equal_integer(code, STATE_OK, 'the file that was looked at is copied')
        call assert_equal_string(read_text(scratch//'/to3'), 'one', 'with its content')
        call write_text(from, 'two')
        call input_copy_unchanged(from, scratch//'/to4', info, .true., shared, code)
        call assert_equal_integer(code, STATE_BUSY, 'a file changed since then is not copied')
    end subroutine check_copy

    subroutine check_open()
        type(file_info_t) :: info

        call file_info(root, info, status)
        call check_opens('src/a.f90', info%device, info%id, .false., .true., 'a file')
        call check_opens('src', info%device, info%id, .false., .false., 'a folder')
        call check_opens('src/../src.txt', info%device, info%id, .false., .false., &
            'a path with ..')
        call check_opens('src/a.f90', info%device, info%id + 1, .false., .false., &
            'a file of an exchanged root')
        call link_create('src', root//'/way', status)
        call check_opens('way/a.f90', info%device, info%id, .false., .false., &
            'a file behind a link')
        call check_opens('way/a.f90', info%device, info%id, .true., .true., &
            'a system header behind a link')
        call file_remove(root//'/way', status)
    end subroutine check_open

    subroutine check_opens(path, device, id, follow, expected, what)
        character(len=*), intent(in) :: path, what
        integer(int64), intent(in) :: device, id
        logical, intent(in) :: follow, expected
        type(file_t) :: file
        integer :: code

        call input_open(root, path, device, id, follow, file, code)
        call assert_true((code == STATE_OK) .eqv. expected, 'opening '//what)
        if (code == STATE_OK) call file_close(file, status)
    end subroutine check_opens

    subroutine check_missing()
        logical :: missing, known

        missing = missing_folder(root, 'src/no/where', known)
        call assert_true(missing .and. known, 'a folder that does not exist is missing')
        missing = missing_folder(root, 'src/build', known)
        call assert_true(.not. missing .and. known, 'a folder that exists is not')
        missing = missing_folder(root, 'src.txt/x', known)
        call assert_true(.not. known, 'a file in the way is neither')
        call link_create('nothing', root//'/way', status)
        missing = missing_folder(root, 'way', known)
        call assert_true(.not. known, 'and so is a link that leads nowhere')
        call file_remove(root//'/way', status)
    end subroutine check_missing

end program test_input_tree
