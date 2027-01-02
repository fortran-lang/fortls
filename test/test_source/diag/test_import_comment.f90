module test_import_comment
    implicit none
    integer, parameter :: wp = kind(1.0d0)
    type :: point_t
        real(wp) :: x
    end type point_t
    abstract interface
        subroutine callback(a, p)
            import :: wp, point_t ! kind and type from the module
            real(wp), intent(in) :: a
            type(point_t), intent(inout) :: p
        end subroutine callback
        function func(a) result(r)
            import, only: wp ! working precision
            real(wp), intent(in) :: a
            real(wp) :: r
        end function func
    end interface
end module test_import_comment
