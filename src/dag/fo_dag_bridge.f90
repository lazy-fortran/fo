module fo_dag_bridge
    use, intrinsic :: iso_fortran_env, only: error_unit
    use fortsched_dag, only: dag_t, dag_init, dag_add_node, dag_find_node, &
        dag_add_edge, MAX_NODES
    use fo_scan, only: scan_unit_t, MAX_PATH, scan_provides_name
    implicit none
    private
    public :: build_dag_from_units, dag_find_source_provider, dag_cycle_path

contains

    subroutine build_dag_from_units(units, n_units, dag, filenames, &
            is_test_arr, is_prog_arr, ierr)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        type(dag_t), intent(out) :: dag
        character(len=MAX_PATH), allocatable, optional, intent(out) :: filenames(:)
        logical, allocatable, optional, intent(out) :: is_test_arr(:)
        logical, allocatable, optional, intent(out) :: is_prog_arr(:)
        !! Indexed by node, at least MAX_NODES long.
        integer, optional, intent(out) :: ierr
        !! Nonzero when a unit cannot be given a node.  Without ierr the
        !! diagnostic is still written and the graph is left incomplete; the
        !! process is never stopped.

        integer :: i, j, node_id, dep_id, capacity
        integer :: unit_nodes(n_units), module_nodes(n_units)
        character(len=256) :: program_label
        character(len=32) :: suffix

        if (present(ierr)) ierr = 0
        call dag_init(dag, MAX_NODES)
        ! A unit adds at most a module node and a program node.
        capacity = max(MAX_NODES, 2*n_units)
        if (present(filenames)) allocate (filenames(capacity), source=repeat(' ', MAX_PATH))
        if (present(is_test_arr)) allocate (is_test_arr(capacity), source=.false.)
        if (present(is_prog_arr)) allocate (is_prog_arr(capacity), source=.false.)
        unit_nodes = 0
        module_nodes = 0

        do i = 1, n_units
            if (len_trim(units(i)%module_name) > 0) then
                node_id = dag_add_node(dag, trim(units(i)%module_name))
                if (node_id == 0) then
                    call report_node_limit(units(i)%filename, ierr)
                    return
                end if
                if (node_id > 0) then
                    unit_nodes(i) = node_id
                    module_nodes(i) = node_id
                    if (present(filenames)) filenames(node_id) = units(i)%filename
                    if (present(is_test_arr)) is_test_arr(node_id) = units(i)%is_test
                end if
            end if
            if (units(i)%is_program) then
                ! PROGRAM names are private to each executable; different
                ! sources may legally declare the same name. Their build
                ! identities must remain distinct, or the later source
                ! replaces the earlier one and leaves an unbuilt public test.
                program_label = units(i)%program_name
                node_id = dag_find_node(dag, trim(program_label))
                if (node_id > 0) then
                    write (suffix, '(i0)') i
                    program_label = trim(program_label)//'#program'//trim(suffix)
                end if
                node_id = dag_add_node(dag, trim(program_label))
                if (node_id == 0) then
                    call report_node_limit(units(i)%filename, ierr)
                    return
                end if
                if (node_id > 0) then
                    unit_nodes(i) = node_id
                    if (present(filenames)) filenames(node_id) = units(i)%filename
                    if (present(is_test_arr)) is_test_arr(node_id) = units(i)%is_test
                    if (present(is_prog_arr)) is_prog_arr(node_id) = .true.
                end if
            end if
        end do

        do i = 1, n_units
            node_id = unit_nodes(i)
            if (node_id == 0) cycle

            ! A source that defines a module and a program has two nodes;
            ! both need its dependencies, or the module node is scheduled
            ! before the modules the source uses exist.
            do j = 1, units(i)%n_deps
                dep_id = dag_find_source_provider(units, n_units, dag, units(i)%deps(j))
                if (dep_id == 0) cycle
                if (dep_id /= node_id) call dag_add_edge(dag, node_id, dep_id)
                if (module_nodes(i) > 0 .and. module_nodes(i) /= node_id .and. &
                    dep_id /= module_nodes(i)) &
                    call dag_add_edge(dag, module_nodes(i), dep_id)
            end do
            if (module_nodes(i) > 0 .and. module_nodes(i) /= node_id) &
                call dag_add_edge(dag, node_id, module_nodes(i))
        end do
    end subroutine build_dag_from_units

    subroutine report_node_limit(filename, ierr)
        character(len=*), intent(in) :: filename
        integer, intent(out), optional :: ierr

        write (error_unit, '(a,i0,a)') 'fo: dependency graph is full at ', &
            MAX_NODES, ' units; cannot add '//trim(filename)
        if (present(ierr)) ierr = 1
    end subroutine report_node_limit

    integer function dag_find_source_provider(units, n_units, dag, name) result(node)
        type(scan_unit_t), intent(in) :: units(:)
        integer, intent(in) :: n_units
        type(dag_t), intent(in) :: dag
        character(len=*), intent(in) :: name
        integer :: i

        node = dag_find_node(dag, trim(name))
        if (node > 0) return
        do i = 1, n_units
            if (.not. scan_provides_name(units(i), name)) cycle
            node = dag_find_node(dag, trim(units(i)%module_name))
            return
        end do
    end function dag_find_source_provider

    function dag_cycle_path(dag, order, n_order) result(path)
        !! One dependency cycle among the nodes a topological sort left out,
        !! as "a -> b -> ... -> a" where each unit uses the next. Every
        !! leftover node has an edge to another leftover node, so walking
        !! those edges must revisit a node.
        type(dag_t), intent(in) :: dag
        integer, intent(in) :: order(:), n_order
        character(len=:), allocatable :: path
        logical :: left(dag%n_nodes)
        integer :: step(dag%n_nodes), seen_at(dag%n_nodes)
        integer :: i, k, node, nxt, n

        left = .true.
        do i = 1, n_order
            left(order(i)) = .false.
        end do
        path = ''
        node = findloc(left, .true., dim=1)
        if (node == 0) return
        seen_at = 0
        n = 0
        do while (seen_at(node) == 0)
            n = n + 1
            step(n) = node
            seen_at(node) = n
            nxt = 0
            do k = 1, dag%nodes(node)%n_edges
                if (left(dag%nodes(node)%edges(k))) then
                    nxt = dag%nodes(node)%edges(k)
                    exit
                end if
            end do
            if (nxt == 0) return
            node = nxt
        end do
        path = dag%nodes(node)%label
        do i = seen_at(node) + 1, n
            path = path//' -> '//dag%nodes(step(i))%label
        end do
        path = path//' -> '//dag%nodes(node)%label
    end function dag_cycle_path

end module fo_dag_bridge
