program test_hook_precommit_fetch
    use fo_test_hook, only: hook_fetch
    implicit none

    call hook_fetch()
end program test_hook_precommit_fetch
