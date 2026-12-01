! { dg-do run }
!
! PR XYZZY
module m
type t(k)
  integer, kind :: k
  integer :: i = 7
end type
type u(n)
  integer, len :: n
  integer :: j = 8
  real :: a(n)
  character(n) :: s
end type
type w
  type(u(4)) :: cu
  integer :: q = 5
end type
type(u(3)) :: mu
type(w) :: mw
type(u(2)) :: mua(2)
contains
subroutine s(first)
  logical :: first
  type(t(4)), save :: v
  type(u(3)), save :: sw
  type(w), save :: sww
  type(u(2)), allocatable, save :: sa
  if (first) then
    if (v%i /= 7) stop 1
    if (sw%j /= 8 .or. sw%n /= 3 .or. size (sw%a) /= 3 .or. len (sw%s) /= 3) stop 2
    if (sww%q /= 5 .or. sww%cu%n /= 4 .or. size (sww%cu%a) /= 4) stop 3
    if (allocated (sa)) stop 4
    v%i = 99
    sw%j = 98
    sw%a = 1.5
    sw%s = 'xyz'
    sww%cu%a = 2.5
    allocate (sa)
    sa%a = 3.5
  else
    if (v%i /= 99 .or. sw%j /= 98 .or. any (sw%a /= 1.5) .or. sw%s /= 'xyz') stop 5
    if (any (sww%cu%a /= 2.5)) stop 6
    if (.not. allocated (sa)) stop 7
    if (any (sa%a /= 3.5) .or. sa%n /= 2) stop 8
  end if
end
end module m
use m
call s(.true.)
call s(.false.)
call s(.false.)
if (mu%n /= 3 .or. mu%j /= 8 .or. size (mu%a) /= 3 .or. len (mu%s) /= 3) stop 9
mu%a = [1.0, 2.0, 3.0]
mu%s = 'abc'
if (sum (mu%a) /= 6.0 .or. mu%s /= 'abc') stop 10
if (mw%q /= 5 .or. mw%cu%n /= 4 .or. size (mw%cu%a) /= 4) stop 11
mw%cu%a = 1.0
if (sum (mw%cu%a) /= 4.0) stop 12
if (mua(1)%n /= 2 .or. size (mua(2)%a) /= 2 .or. mua(1)%j /= 8) stop 13
mua(2)%a = 4.0
if (sum (mua(2)%a) /= 8.0) stop 14
end
