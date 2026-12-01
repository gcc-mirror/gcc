! { dg-do run }
!
! PR XYZZY
module m
type u(n)
  integer, len :: n
  integer :: j = 8
  real :: a(n)
  character(n) :: s
end type
type v(k, n, l)
  integer, kind :: k
  integer, len :: n, l
  integer(k) :: i = 3
  real(k) :: b(n, l)
end type
type(u(3)) :: mi = u(3)(j=1, a=[1.0, 2.0, 3.0], s='pqr')
type(v(8, 2, 3)) :: mv
type(u(2)), private :: mp
contains
subroutine blk (first)
  logical :: first
  block
    type(u(4)), save :: bs
    if (first) then
      if (bs%n /= 4 .or. bs%j /= 8 .or. size (bs%a) /= 4) stop 1
      bs%a = 9.0
    else
      if (any (bs%a /= 9.0)) stop 2
    end if
  end block
end
subroutine ss (first)
  logical :: first
  type(u(2)) :: arr(3)
  save
  if (first) then
    if (arr(3)%n /= 2 .or. size (arr(3)%a) /= 2 .or. arr(1)%j /= 8) stop 3
    arr(2)%a = 7.0
  else
    if (any (arr(2)%a /= 7.0)) stop 4
  end if
end
recursive subroutine rs (k)
  integer :: k
  type(u(3)), save :: r
  if (k == 2) then
    if (r%n /= 3 .or. size (r%a) /= 3) stop 5
    r%a = real (k)
  end if
  if (k > 0) call rs (k - 1)
  if (k == 0 .and. any (r%a /= 2.0)) stop 6
end
integer function getp ()
  mp%a = 2.0
  getp = int (sum (mp%a)) + mp%n
end
end module m
use m
call blk (.true.)
call blk (.false.)
call ss (.true.)
call ss (.false.)
call rs (2)
if (mi%n /= 3 .or. mi%j /= 1 .or. any (mi%a /= [1.0, 2.0, 3.0]) .or. mi%s /= 'pqr') stop 7
if (mv%n /= 2 .or. mv%l /= 3 .or. any (shape (mv%b) /= [2, 3]) .or. kind (mv%b) /= 8 .or. mv%i /= 3) stop 8
mv%b = 1.0_8
if (sum (mv%b) /= 6.0_8) stop 9
if (getp () /= 6) stop 10
mi = u(3)(j=4, a=[4.0, 5.0, 6.0], s='xyz')
if (mi%j /= 4 .or. any (mi%a /= [4.0, 5.0, 6.0]) .or. mi%s /= 'xyz') stop 11
end
