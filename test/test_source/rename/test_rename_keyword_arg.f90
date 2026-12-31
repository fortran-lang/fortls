module test_rename_keyword_arg
    implicit none
contains

    subroutine foo(n)
        integer, intent(in) :: n
        print *, n
    end subroutine foo

    subroutine bar()
        integer :: n, size, i
        integer :: a(3)
        call foo(n=n)
        inquire(file='x', size=size)
        print *, (a(i), i=1, 3)
        print *, i
        if (n == n) print *, n
    end subroutine bar

end module test_rename_keyword_arg
