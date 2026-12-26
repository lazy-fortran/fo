program test_gremlin_paths
    !! Names and process identities in the records of Gremlin.
    use fo_test_harness, only: assert_true, assert_equal_string, finish_assertions
    use fo_gremlin_paths, only: gremlin_key, own_identity, process_is, STATE_OK
    implicit none
    character(len=:), allocatable :: identity
    integer :: number, code

    ! Computed in Python with integers of any size. Other keys would hide the
    ! folders of running lanes.
    call assert_equal_string(gremlin_key(''), '14650fb0739d0383', 'key of no text')
    call assert_equal_string(gremlin_key('host-work'), '952af9b6bccb560d', 'key of a name')

    call own_identity(number, identity, code)
    call assert_true(code == STATE_OK, 'this process has an identity')
    call assert_true(process_is(number, identity), 'this process is itself')
    call assert_true(.not. process_is(number, identity//'1'), &
        'a process with the same number and another identity is another one')
    call assert_true(.not. process_is(number, ''), 'no identity fits no process')
    call finish_assertions()
end program test_gremlin_paths
