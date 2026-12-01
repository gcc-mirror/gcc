! { dg-do run }
!
! PR XYZZY
module m
type t(k, kc)
  integer, kind :: k, kc
  integer(k) :: i = k * 2
  integer(k) :: a(3) = [integer(k) :: 1, 2, 3]
  real(k) :: r(2, 2) = reshape ([1.0, 2.0, 3.0, 4.0], [2, 2])
  logical(k) :: l(2) = [.true., .false.]
  complex(k) :: z(2) = [(1.0, 0.0), (0.0, 1.0)]
  character(kind=kc, len=2) :: c(2) = [character(len=2) :: 'ab', 'cd']
  integer(k) :: h = huge (0_4)
end type
type(t(8, 1)) :: x
type(t(4, 1)) :: x4
end module
use m
type(t(4, 1)) :: y
if (x%i /= 16 .or. kind (x%i) /= 8) stop 1
if (any (x%a /= [1, 2, 3]) .or. kind (x%a) /= 8) stop 2
if (any (x%r /= reshape ([1.0_8, 2.0_8, 3.0_8, 4.0_8], [2, 2]))) stop 3
if (any (x%l .neqv. [.true., .false.]) .or. kind (x%l) /= 8) stop 4
if (any (x%z /= [(1.0_8, 0.0_8), (0.0_8, 1.0_8)]) .or. kind (x%z) /= 8) stop 5
if (any (x%c /= ['ab', 'cd'])) stop 6
if (y%i /= 8 .or. kind (y%i) /= 4 .or. any (y%a /= [1, 2, 3])) stop 8
if (x%h /= huge (0_4) .or. x4%h /= huge (0_4)) stop 9
end
