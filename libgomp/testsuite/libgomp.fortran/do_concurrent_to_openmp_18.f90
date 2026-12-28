! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 129374

program main
  implicit none
  integer, parameter :: h = huge (1)
  integer(1), parameter :: lo = -huge (0_1) - 1_1, hi = huge (0_1)
  integer :: a(-128:127), b(-128:127, 3), c(0:3)

  ! Constant limits.
  a = 0
  do concurrent (integer(1) :: k1 = lo:hi)
    a(k1) = a(k1) + 1
  end do
  if (any (a /= 1)) stop 1
  a = 0
  do concurrent (integer(1) :: k2 = 120:-120:-1)
    a(k2) = a(k2) + 1
  end do
  if (sum (a) /= 241 .or. any (a(-120:120) /= 1)) stop 2
  b = 0
  do concurrent (integer(1) :: k3 = lo:hi, i3 = 1:3, mod (int (k3) + i3, 2) == 0)
    b(k3,i3) = b(k3,i3) + 1
  end do
  if (sum (b) /= 384 .or. any (b > 1)) stop 3
  c = 0
  do concurrent (integer :: k4 = h-3:h)
    c(h - k4) = c(h - k4) + 1
  end do
  if (any (c /= 1)) stop 4
  c = 0
  do concurrent (integer :: k5 = -h-1:h:2**30)
    c(k5 / 2**30 + 2) = c(k5 / 2**30 + 2) + 1
  end do
  if (any (c /= 1)) stop 5
  a = 0
  do concurrent (integer(1) :: k6 = hi:0_1:-1_1)
    a(k6) = a(k6) + 1
  end do
  if (sum (a) /= 128 .or. any (a(0:127) /= 1)) stop 11
  b = 0
  do concurrent (integer(1) :: k7 = hi:0_1:-1_1, i7 = 1:3)
    b(k7,i7) = b(k7,i7) + 1
  end do
  if (sum (b) /= 384 .or. any (b(0:127,:) /= 1)) stop 12

  call limits1 (lo, hi, 256)
  call limits1 (-120_1, 120_1, 241)
  call limits1 (3_1, 5_1, 3)
  call limits1 (hi, lo, 0)
  call limits4 (h - 3, h, 1, 4)
  call limits4 (-h - 1, h, 2**30, 4)
  call limits4 (h, -h - 1, -2**30, 4)
  call limits4 (h, -h - 1, 1, 0)
  call unit_step (h - 3, h, 4)
  call unit_step (-h - 1, -h + 2, 4)
  call unit_step (h, -h - 1, 0)
contains
  subroutine limits1 (s, e, n)
    integer(1), value :: s, e
    integer :: n
    a = 0
    do concurrent (integer(1) :: k = s:e)
      a(k) = a(k) + 1
    end do
    if (sum (a) /= n .or. any (a > 1)) stop 6
    b = 0
    do concurrent (integer(1) :: m = s:e, i = 1:3)
      b(m,i) = b(m,i) + 1
    end do
    if (sum (b) /= 3 * n .or. any (b > 1)) stop 7
  end subroutine
  subroutine limits4 (s, e, st, n)
    integer, value :: s, e, st
    integer :: n
    c = 0
    do concurrent (integer :: k = s:e:st)
      c((int (k, 8) - s) / st) = c((int (k, 8) - s) / st) + 1
    end do
    if (sum (c) /= n .or. any (c > 1)) stop 8
  end subroutine
  subroutine unit_step (s, e, n)
    integer, value :: s, e
    integer :: n
    c = 0
    do concurrent (integer :: k = s:e)
      c(k - s) = c(k - s) + 1
    end do
    if (sum (c) /= n .or. any (c > 1)) stop 9
    c = 0
    do concurrent (integer :: k = e:s:-1)
      c(k - s) = c(k - s) + 1
    end do
    if (sum (c) /= n .or. any (c > 1)) stop 10
  end subroutine
end program
