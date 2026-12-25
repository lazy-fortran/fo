module fo_external_modules
    !! Locate Fortran module files that a project declares but does not define.
    !!
    !! `[build] external-modules` in fpm.toml names modules such as `hdf5` or
    !! `netcdf` that come from a system package.  fpm uses the list only to keep
    !! those names out of the dependency graph, but gfortran still has to be
    !! told where the `.mod` file lives: unlike C headers it does not search
    !! /usr/include for modules, and it ignores CPATH for them.  Without a -I
    !! the compile fails with "Cannot open module file", which reads like a
    !! missing library even though the package is installed.
    !!
    !! Rather than map module names onto package names, which differ across
    !! distributions, this searches the system module directories for the
    !! declared module file itself and returns the directories that hold one.

    use fortstd_string, only: to_lower
    use fo_reserve, only: reserve
    use fo_util, only: environment_text
    implicit none
    private

    public :: collect_external_module_dirs

    !> Colon-separated override, searched ahead of the built-in list.  Needed
    !> for module trees a package manager puts somewhere unusual, and for
    !> Spack, Nix, or module-file environments that install outside /usr.
    character(len=*), parameter :: SEARCH_PATH_ENV = 'FO_MODULE_PATH'

contains

    subroutine collect_external_module_dirs(names, n_names, dirs, n_dirs)
        !! Append, to `dirs`, each distinct directory holding one of the named
        !! modules.  Names that are not found anywhere are skipped without
        !! error: a declared external module may legitimately be an include
        !! file rather than a module, or be unused on this build.
        character(len=*), intent(in) :: names(:)
        integer, intent(in) :: n_names
        character(len=*), allocatable, intent(inout) :: dirs(:)
        integer, intent(inout) :: n_dirs

        character(len=512), allocatable :: search(:)
        character(len=512) :: candidate
        character(len=128) :: lower_name
        integer :: n_search, i, j
        logical :: exists

        call build_search_path(search, n_search)

        do i = 1, n_names
            if (len_trim(names(i)) == 0) cycle
            lower_name = to_lower(trim(names(i)))
            do j = 1, n_search
                candidate = trim(search(j))//'/'//trim(lower_name)//'.mod'
                inquire (file=trim(candidate), exist=exists)
                if (.not. exists) cycle
                call add_unique_dir(trim(search(j)), dirs, n_dirs)
                exit
            end do
        end do
    end subroutine collect_external_module_dirs

    subroutine build_search_path(search, n_search)
        !! FO_MODULE_PATH entries first, then the directories distributions
        !! actually install gfortran modules into.
        character(len=512), allocatable, intent(inout) :: search(:)
        integer, intent(out) :: n_search

        character(len=:), allocatable :: env_value
        integer :: start, pos

        n_search = 0
        call environment_text(SEARCH_PATH_ENV, env_value)
        env_value = env_value//':'
        start = 1
        do pos = 1, len(env_value)
            if (env_value(pos:pos) /= ':') cycle
            if (pos > start) &
                call add_search_dir(env_value(start:pos - 1), search, n_search)
            start = pos + 1
        end do

        call add_search_dir('/usr/include', search, n_search)
        call add_search_dir('/usr/local/include', search, n_search)
        call add_search_dir('/usr/lib/gfortran/modules', search, n_search)
        call add_search_dir('/usr/lib64/gfortran/modules', search, n_search)
        call add_search_dir('/usr/include/gfortran', search, n_search)
        call add_search_dir('/usr/include/x86_64-linux-gnu', search, n_search)
        call add_search_dir('/usr/include/aarch64-linux-gnu', search, n_search)
        call add_search_dir('/opt/homebrew/include', search, n_search)
    end subroutine build_search_path

    subroutine add_search_dir(dir, search, n_search)
        character(len=*), intent(in) :: dir
        character(len=512), allocatable, intent(inout) :: search(:)
        integer, intent(inout) :: n_search

        integer :: i

        if (len_trim(dir) == 0) return
        do i = 1, n_search
            if (trim(search(i)) == trim(adjustl(dir))) return
        end do
        n_search = n_search + 1
        call reserve(search, n_search)
        search(n_search) = trim(adjustl(dir))
    end subroutine add_search_dir

    subroutine add_unique_dir(dir, dirs, n_dirs)
        character(len=*), intent(in) :: dir
        character(len=*), allocatable, intent(inout) :: dirs(:)
        integer, intent(inout) :: n_dirs

        integer :: i

        do i = 1, n_dirs
            if (trim(dirs(i)) == trim(dir)) return
        end do
        n_dirs = n_dirs + 1
        call reserve(dirs, n_dirs)
        dirs(n_dirs) = trim(dir)
    end subroutine add_unique_dir

end module fo_external_modules
