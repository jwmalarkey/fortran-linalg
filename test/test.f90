module test
    implicit none
contains

    subroutine test_1()
        print *, "new phone, who dis?"
    end subroutine test_1

end module test

program run_tests
    use test
    implicit none

    call test_1()

end program run_tests
