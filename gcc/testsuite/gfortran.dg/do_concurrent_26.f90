! { dg-do run }
!
! PR 129372

module m
  implicit none
  integer, parameter :: n = 20
  integer :: r(n)
contains
  subroutine s1 (a, b)
    integer :: a(:,:), b(:)
    integer :: i
    do concurrent (i = 1:n) local_init(a) local(b)
      b = i
      a(1,1) = a(1,1) + i
      r(i) = sum (a) + sum (b) + ubound (a, 2) + size (b)
      a = -1
    end do
  end subroutine
  subroutine s2 (a, b, k)
    integer :: k
    integer :: a(0:), b(k:, -2:)
    integer :: i
    do concurrent (i = 1:n) local_init(a, b)
      a(0) = a(0) + i
      b(k, -2) = 100 * i
      r(i) = a(0) + b(k, -2) + lbound (b, 1) + ubound (b, 2) &
             + a(ubound (a, 1))
    end do
  end subroutine
  subroutine s3 (c)
    character(len=*) :: c(:)
    call inner
  contains
    subroutine inner
      integer :: i
      do concurrent (i = 1:n) local_init(c)
        c(1)(1:1) = achar (64 + i)
        r(i) = iachar (c(1)(1:1)) + len (c) + size (c)
      end do
    end subroutine
  end subroutine
end module

program main
  use m
  implicit none
  integer :: x(6,8), y(10), z(5), w(3,4), i
  character(len=5) :: c(2)

  x = reshape ([(i, i = 1, 48)], [6, 8])
  y = 7
  call s1 (x(1:5:2, 2:8:3), y(10:1:-3))
  do i = 1, n
    if (r(i) /= sum (x(1:5:2, 2:8:3)) + 5 * i + 3 + 4) stop 1
  end do
  if (any (x /= reshape ([(i, i = 1, 48)], [6, 8])) .or. any (y /= 7)) &
    stop 2

  z = [10, 20, 30, 40, 50]
  w = 1
  call s2 (z, w, 7)
  do i = 1, n
    if (r(i) /= 10 + 101 * i + 7 + 1 + 50) stop 3
  end do
  if (any (z /= [10, 20, 30, 40, 50]) .or. any (w /= 1)) stop 4

  c = 'abcde'
  call s3 (c)
  do i = 1, n
    if (r(i) /= 64 + i + 5 + 2) stop 5
  end do
  if (any (c /= 'abcde')) stop 6
end program
