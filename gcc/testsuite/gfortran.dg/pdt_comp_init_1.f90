! { dg-do run }
!
! PR XYZZY
module m
type t(k)
  integer, kind :: k
  integer :: i = 21
  real(k) :: r(2) = [1.0, 2.0]
end type
type u(n)
  integer, len :: n
  integer :: j = 31
end type
type w
  type(t(4)) :: c
  type(t(8)) :: c8(2)
  type(t(4)) :: ce = t(4)(i=5)
  integer :: j = 22
end type
type, extends(w) :: wx
  type(t(8)) :: d
end type
type nest
  type(w) :: in
end type
type wl
  type(u(3)) :: cu
end type
type(w) :: mw
type(nest) :: mn
end module
use m
type(w) :: x
type(wx) :: xx
type(nest) :: xn
type(w), allocatable :: xa
type(wl) :: xl
if (x%c%i /= 21 .or. any (x%c%r /= [1.0, 2.0]) .or. x%j /= 22) stop 1
if (any (x%c8%i /= 21) .or. kind (x%c8(1)%r) /= 8) stop 2
if (x%ce%i /= 5 .or. any (x%ce%r /= [1.0, 2.0])) stop 3
if (xx%c%i /= 21 .or. xx%d%i /= 21 .or. kind (xx%d%r) /= 8) stop 4
if (xn%in%c%i /= 21 .or. xn%in%ce%i /= 5) stop 5
if (mw%c%i /= 21 .or. mw%ce%i /= 5 .or. mn%in%c8(2)%i /= 21) stop 6
allocate (xa)
if (xa%c%i /= 21 .or. xa%ce%i /= 5) stop 7
deallocate (xa)
if (xl%cu%n /= 3 .or. xl%cu%j /= 31) stop 8
end
