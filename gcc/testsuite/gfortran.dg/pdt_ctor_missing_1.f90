! { dg-do compile }
!
! PR XYZZY
module m
  type u(n)
    integer, len :: n
    integer :: j = 8
    real :: a(n)
  end type
  type(u(3)) :: x = u(3)(j=1) ! { dg-error "No initializer for component" }
  type(u(3)) :: y = u(3)(j=1, a=[1.0, 2.0, 3.0]), z
contains
  subroutine s
    type(u(2)) :: v
    v = u(2)(j=2) ! { dg-error "No initializer for component" }
  end
end module m
