! { dg-do run }
!
! PR XYZZY
module m
type base(k)
  integer, kind :: k
  integer :: b = 1
end type
type, extends(base) :: ext
  integer :: e = 2
end type
type, extends(ext) :: ext2
  integer :: f = 3
end type
type lb(n)
  integer, len :: n
  integer :: b = 4
  real :: a(n)
end type
type, extends(lb) :: lext
  integer :: e = 5
end type
type(ext(4)) :: x
type(ext2(4)) :: x2
end module
use m
type(ext(4)) :: lx
type(ext2(8)) :: lx2
type(lext(3)) :: ly
if (x%b /= 1 .or. x%e /= 2) stop 1
if (x2%b /= 1 .or. x2%e /= 2 .or. x2%f /= 3) stop 2
if (lx%b /= 1 .or. lx%e /= 2) stop 3
if (lx2%b /= 1 .or. lx2%e /= 2 .or. lx2%f /= 3) stop 4
if (ly%n /= 3 .or. ly%b /= 4 .or. ly%e /= 5 .or. size (ly%a) /= 3) stop 5
ly%a = 1.0
if (sum (ly%a) /= 3.0) stop 6
end
