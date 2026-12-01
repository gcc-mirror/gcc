! { dg-do run }
!
! PR XYZZY
module m
type t(k)
  integer, kind :: k
  integer :: i = 21
  real(k) :: r(2) = [1.0, 2.0]
end type
type base(k)
  integer, kind :: k
  type(t(k)) :: bc
end type
type, extends(base) :: ext
  type(t(k)) :: ec
  type(t(8)) :: e8
end type
type w
  type(t(4)) :: c
end type
type, extends(w) :: wx
  type(t(8)) :: d
end type
type nest
  type(w) :: in
  type(wx) :: inx
end type
end module
use m
type(ext(4)) :: x
type(nest) :: n
if (x%bc%i /= 21 .or. kind (x%bc%r) /= 4 .or. kind (x%ec%r) /= 4) stop 1
if (x%e8%i /= 21 .or. kind (x%e8%r) /= 8) stop 2
if (n%in%c%i /= 21 .or. n%inx%c%i /= 21 .or. n%inx%d%i /= 21) stop 3
if (any (n%inx%d%r /= [1.0, 2.0]) .or. kind (n%inx%d%r) /= 8) stop 4
end
