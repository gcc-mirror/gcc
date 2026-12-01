! { dg-do run }
!
! PR 128771
module m
  type inner
    integer :: p = 5
  end type

  type t(k)
    integer, kind :: k
    integer :: i = 3
    real :: r(2) = [1.0, 2.0]
    character(4) :: c = 'abcd'
    type(inner) :: in
    integer, allocatable :: a(:)
    integer, pointer :: ptr => null()
  end type

  type u(n)
    integer, len :: n
    integer :: j = 51
  end type

  type(t(4)) :: x
  type(t(8)) :: y(3)
  type(t(4)) :: z = t(4)(i=10)
  type(u(5)) :: w
end module m

use m
integer :: i
if (x%i /= 3 .or. any (x%r /= [1.0, 2.0]) .or. x%c /= 'abcd') stop 1
if (x%in%p /= 5 .or. allocated (x%a) .or. associated (x%ptr)) stop 2
do i = 1, 3
  if (y(i)%i /= 3 .or. y(i)%in%p /= 5) stop 3
end do
if (z%i /= 10 .or. z%c /= 'abcd') stop 4
if (w%n /= 5 .or. w%j /= 51) stop 5
end
