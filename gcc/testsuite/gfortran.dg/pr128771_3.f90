! { dg-do compile }
!
! PR 128771
module m
  type u(n)
    integer, len :: n
    integer :: j = 8
    real :: a(n)
    character(n) :: s
  end type
  type(u(3)) :: mi = u(3)(j=1, a=[1.0, 2.0, 3.0], s='pqr')
  type(u(2)) :: mu
end module m
