program test_json_build_threads
    !! fo builds JSON records from many OpenMP threads at once. Each thread's
    !! keys and string values must keep their own lengths: gfortran keeps the
    !! length of a deferred-length function result passed on as an argument
    !! in a static of the caller, which concurrent calls would share.
    use fortstd_json_build, only: json_builder_t, json_reset, json_object_start, &
        json_object_end, json_key, json_value_string
    use fo_test_harness, only: assert_true, finish_assertions
    implicit none

    integer, parameter :: n = 20000
    integer :: k, wrong

    wrong = 0
    !$omp parallel do schedule(dynamic, 1) reduction(+:wrong)
    do k = 1, n
        if (.not. record_ok(k)) wrong = wrong + 1
    end do
    !$omp end parallel do
    call assert_true(wrong == 0, 'every concurrently built record is exact')
    call finish_assertions()
    write (*, '(a)') 'json build threads: passed'

contains

    logical function record_ok(k)
        integer, intent(in) :: k
        type(json_builder_t) :: jb
        character(len=:), allocatable :: name, val

        name = repeat('k', 1 + mod(k, 37))
        val = repeat('v', 1 + mod(7*k, 53))
        call json_reset(jb)
        call json_object_start(jb)
        call json_key(jb, name)
        call json_value_string(jb, val)
        call json_object_end(jb)
        ! The buffer itself: a deferred-length result here would share
        ! the static this test is about.
        record_ok = jb%buf%buf(:jb%buf%n) == '{"'//name//'":"'//val//'"}'
    end function record_ok
end program test_json_build_threads
