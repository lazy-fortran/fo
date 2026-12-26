program test_hook_precommit_cmake
    use fo_test_hook, only: hook_cmake
    implicit none

    call hook_cmake()
end program test_hook_precommit_cmake
