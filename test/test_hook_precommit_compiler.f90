program test_hook_precommit_compiler
    use fo_test_hook, only: hook_compiler
    implicit none

    call hook_compiler()
end program test_hook_precommit_compiler
