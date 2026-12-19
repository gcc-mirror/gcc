! { dg-do run }
! { dg-additional-options "-O2 -std=f2023" }
! { dg-add-options ieee }
!
! PR fortran/129583 - F2023 enhancements for BOZ literal constants

program p
  implicit none
  integer :: k, m(2), i, j
  real    :: x, y(2)
  enum, bind(c)
     enumerator :: cc = z'4', dd = b'111', ee = o'11'
  end enum
  type :: t1
     integer :: i = z'01'
  end type t1
  type(t1), parameter :: t2 = t1()
  type(t1)            :: t3 = t1()
  data x/z'01'/
  data k/z'02'/
  y = [ real :: z'01', nearest(0.0,1.0)]
  if (y(1) /= x) stop 1
  m = [integer :: z'02', 3.0]
  if (m(1) /= k) stop 2
  if (m(2) /= 3) stop 3
  k = z'04'
  x = z'05'
  if (cc /= k) stop 4
  if (dd /= 7) stop 5
  if (ee /= 9) stop 6
  if (x /= real (z'05')) stop 7
  if (any ([ integer :: (z'1', i = 1, 3) ] /= 1)) stop 8
  if (any ([ integer :: (z'1') ]           /= 1)) stop 9
  if (sum ([ real :: ((z'123', i = 1, 2), j = 1, 2) ]) == 0.) stop 10
  if (t2% i /= 1 .or. t3%i /= 1) stop 11
end program
