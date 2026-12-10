module reexport_inner
   implicit none
   type :: reexport_a_t
      integer :: n = 0
   end type reexport_a_t
   type :: reexport_b_t
      integer :: n = 0
   end type reexport_b_t
end module reexport_inner

module reexport_umbrella
   use reexport_inner
   implicit none
end module reexport_umbrella

module reexport_limited
   use reexport_umbrella, only: reexport_a_t
   implicit none
   private
end module reexport_limited

module reexport_user
   use reexport_limited
   use reexport_umbrella
   implicit none
contains
   subroutine s()
      type(reexport_b_t) :: b
   end subroutine s
end module reexport_user
