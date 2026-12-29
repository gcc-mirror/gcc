! { dg-do run }
!
! PR 130006

module m
  implicit none
  integer :: mv = 5
  type n(k)
    integer, kind :: k = 4
    real(k) :: w
  end type
  type p(k,l)
    integer, kind :: k = 4
    integer, len :: l = 3
    real(k) :: w(l)
  end type
contains
  type(n) function f1(x) result(r)
    real, intent(in) :: x
    r%w = x
  end function
  type(p) function f2(x) result(r)
    real, intent(in) :: x
    r%w = x
  end function
  type(p(8,l=2)) function f3(x) result(r)
    real, intent(in) :: x
    r%w = x
  end function
  type(p(8,:)) function f4(j) result(r)
    integer, intent(in) :: j
    allocatable :: r
    allocate (p(8,j) :: r)
    r%w = j
  end function
  elemental type(n(k=8)) function f5(x) result(r)
    real, intent(in) :: x
    r%w = x
  end function
  type(p(8,mv)) function f7(x)
    real, intent(in) :: x
    allocatable :: f7
    allocate (p(8,mv) :: f7)
    f7%w = x
  end function
  type(n) function f8(x) result(r)
    type(n), pointer :: q
    target :: r
    real, intent(in) :: x
    q => r
    q%w = x
  end function
  type(n(8)) function f9(x)
    type(n(8)), pointer :: q
    target :: f9
    real, intent(in) :: x
    q => f9
    q%w = x
  end function
end module

type(p) function f6(x) result(r)
  use m
  implicit none
  real, intent(in) :: x
  r%w = x
end function

program test
  use m
  implicit none
  interface
    type(p) function f6(x) result(r)
      import p
      real, intent(in) :: x
    end function
  end interface
  type(n) :: a
  type(p) :: b
  type(p(8,2)) :: c
  type(p(8,:)), allocatable :: d
  type(n(8)) :: e(2)
  a = f1(1.)
  if (a%w /= 1.) stop 1
  b = f2(2.)
  if (size (b%w) /= 3) stop 2
  if (any (b%w /= 2.)) stop 3
  c = f3(3.)
  if (kind (c%w) /= 8 .or. size (c%w) /= 2) stop 4
  if (any (c%w /= 3.)) stop 5
  d = f4(4)
  if (size (d%w) /= 4) stop 6
  if (any (d%w /= 4.)) stop 7
  e = f5([5., 6.])
  if (any (e%w /= [5., 6.])) stop 8
  b = f6(7.)
  if (size (b%w) /= 3) stop 9
  if (any (b%w /= 7.)) stop 10
  d = f7(8.)
  if (size (d%w) /= 5) stop 11
  if (any (d%w /= 8.)) stop 12
  a = f8(9.)
  if (a%w /= 9.) stop 14
  e = f9(10.)
  if (any (e%w /= 10.)) stop 15
  call s
contains
  subroutine s
    implicit type(n) (z)
    z%w = 8.
    if (z%w /= 8.) stop 13
  end subroutine
end program
