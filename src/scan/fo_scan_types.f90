module fo_scan_types
    implicit none
    private

    integer, parameter, public :: MAX_NAME = 128
    integer, parameter, public :: MAX_PATH = 512
    ! Initial allocation only: source dependencies grow without truncation.
    integer, parameter, public :: MAX_DEPS = 64

    type, public :: scan_unit_t
        character(len=MAX_PATH) :: filename = ''
        character(len=MAX_NAME) :: module_name = ''
        character(len=MAX_NAME), allocatable :: additional_modules(:)
        character(len=MAX_NAME) :: program_name = ''
        logical :: is_program = .false.
        logical :: is_test = .false.
        !! The file holds a module or submodule and also a program, procedure
        !! or block data outside it. True when the scanner cannot tell (the
        !! regex fallback), so affected selection links such a file everywhere.
        logical :: has_other_units = .false.
        !! Set by a scan of the file itself, not by one of its preprocessed text:
        !! whether a line of it starts a module, the .smod files it writes, and
        !! whether it has no include, no probe for one and no macro of the time.
        logical :: has_module_facts = .false.
        logical :: defines_module = .false.
        logical :: smods_certain = .false.
        logical :: stands_alone = .false.
        !! The parser failed and the line scanner took over.
        logical :: recovered = .false.
        character(len=2*MAX_NAME + 1), allocatable :: smods(:)
        integer :: source_line = 0
        integer :: source_column = 0
        integer :: n_deps = 0
        character(len=MAX_NAME), allocatable :: deps(:)
        integer, allocatable :: dependency_lines(:)
        integer, allocatable :: dependency_columns(:)
    end type scan_unit_t

end module fo_scan_types
