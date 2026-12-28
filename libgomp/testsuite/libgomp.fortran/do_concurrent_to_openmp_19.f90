! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

program main
  implicit none
  integer(1), parameter :: lo = -huge (0_1) - 1_1, hi = huge (0_1)
  integer :: b(-128:127,-128:127)
  b = 0
  do concurrent (integer(1) :: k = lo:hi, m = lo:hi)
    b(k,m) = b(k,m) + 1
  end do
  if (any (b /= 1)) stop 1
  call variable_limits (lo, hi)
  call up (huge (1) - 3, huge (1), 200)
  call up (-huge (1) - 1, -huge (1) + 2, 200)
  call down (-huge (1) + 2, -huge (1) - 1, 200)
contains
  subroutine variable_limits (x, y)
    integer(1), value :: x, y
    b = 0
    do concurrent (integer(1) :: k = x:y, m = x:y)
      b(k,m) = b(k,m) + 1
    end do
    if (any (b /= 1)) stop 2
  end subroutine
  subroutine up (x, y, m)
    integer, value :: x, y, m
    integer :: c(0:3,m)
    c = 0
    do concurrent (integer :: i = x:y, j = 1:m)
      c(i - x,j) = c(i - x,j) + 1
    end do
    if (any (c /= 1)) stop 3
  end subroutine
  subroutine down (x, y, m)
    integer, value :: x, y, m
    integer :: c(0:3,m)
    c = 0
    do concurrent (integer :: i = x:y:-1, j = 1:m)
      c(x - i,j) = c(x - i,j) + 1
    end do
    if (any (c /= 1)) stop 4
  end subroutine
end program
