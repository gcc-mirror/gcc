! { dg-do run }
!
! PR XYZZY
module m
type t(k)
  integer, kind :: k
  integer :: i = 21
  real(k) :: r(2) = [1.0, 2.0]
end type
type(t(8)) :: v = t(8)(i=5)
end module
use m
type(t(4)) :: y
y = t(4)(i=6)
if (v%i /= 5 .or. any (v%r /= [1.0, 2.0]) .or. kind (v%r) /= 8) stop 1
if (y%i /= 6 .or. any (y%r /= [1.0, 2.0])) stop 2
end
