! { dg-do run }
! Test the fix for a regression caused by commit r17-5109 (pdt_bug17.f90)
! The component 'n' was not being set and 'a' was not allocated, for the
! component 'cu' of type'wl'.
!
! Contributed by Jerry Delisle  <jvdelisle@gcc.gnu.org>
!
module m
  type lb(n)
    integer, len :: n
    integer :: b
    real :: a(n)
  end type
  type wl
    type(lb(3)) :: cu
    integer :: j = 9
  end type
end module

  use m
  type(wl) :: y
  integer :: i
  if (y%cu%n /= 3) stop 1
  if (size (y%cu%a) /= 3) stop 2
  y%cu%a = [(real(i), i = 1, y%cu%n)]
  if (int (sum (y%cu%a)) /= 6) stop 3
end
