! { dg-do run }
! { dg-options "" }
!
! PR 129374

program main
  implicit none
  integer :: a(-128:127), b(-128:127, 0:3), n, j, m
  integer(2) :: m2
  integer(8) :: c(0:4)
  integer(1), parameter :: lo = -huge (0_1) - 1_1, hi = huge (0_1)
  integer(1) :: s

  a = 0
  do concurrent (integer(1) :: k1 = lo:hi)
    a(k1) = a(k1) + 1
  end do
  if (any (a /= 1)) stop 1

  a = 0
  do concurrent (integer(1) :: k2 = -120_1:120_1)
    a(k2) = 1
  end do
  if (sum (a) /= 241 .or. a(-120) /= 1 .or. a(120) /= 1) stop 2

  a = 0
  do concurrent (integer(1) :: k3 = hi:lo:-1_1)
    a(k3) = a(k3) + 1
  end do
  if (any (a /= 1)) stop 3

  a = 0
  s = 3_1
  do concurrent (integer(1) :: k4 = lo:hi:s)
    a(k4) = 1
  end do
  if (sum (a) /= 86 .or. a(-128) /= 1 .or. a(127) /= 1) stop 4

  a = 0
  do concurrent (integer(1) :: k5 = lo:hi, mod (int (k5), 2) == 0)
    a(k5) = 1
  end do
  if (sum (a) /= 128 .or. a(126) /= 1 .or. a(127) /= 0) stop 5

  b = 0
  do concurrent (integer(1) :: k6 = lo:hi, i = 0_1:3_1, &
                 mod (int (k6) + int (i), 3) == 0)
    b(k6, i) = 1
  end do
  n = 0
  do j = -128, 127
    do m = 0, 3
      if (mod (j + m, 3) == 0) n = n + 1
    end do
  end do
  if (sum (b) /= n) stop 6

  a = 0
  forall (integer(1) :: k7 = lo:hi) a(k7) = 2
  if (any (a /= 2)) stop 7

  a = 0
  m2 = 0
  do concurrent (integer(2) :: k8 = -huge (m2) - 1_2:huge (m2):256_2)
    a(k8 / 256_2) = 1
  end do
  if (sum (a) /= 256) stop 8

  c = 0
  do concurrent (integer(8) :: k9 = -huge (0_8) - 1_8:huge (0_8):2_8**62)
    c(k9 / 2_8**62 + 2) = 1
  end do
  if (any (c(0:3) /= 1) .or. c(4) /= 0) stop 9

  a = 0
  do concurrent (integer(1) :: k10 = 5_1:4_1)
    a(k10) = 1
  end do
  if (any (a /= 0)) stop 10

  call limits1 (lo, hi, 1_1, 256)
  call limits1 (hi, lo, -1_1, 256)
  call limits1 (-120_1, 120_1, 7_1, 35)
  call limits1 (lo, 5_1, 2_1, 67)
  call limits1 (hi, lo, 1_1, 0)
  call limits4 (huge (n) - 3, huge (n), 1, 4)
  call limits4 (-huge (n) - 1, -huge (n) + 2, 1, 4)
  call limits4 (-huge (n) - 1, huge (n), 2**30, 4)
  call limits4 (3, -huge (n) - 1, -2**30, 3)
contains
  subroutine limits1 (s, e, st, n)
    integer(1), value :: s, e, st
    integer :: n
    a = 0
    do concurrent (integer(1) :: k = s:e:st)
      a(k) = a(k) + 1
    end do
    if (sum (a) /= n .or. any (a > 1)) stop 11
    a = 0
    do concurrent (integer(1) :: m = s:e:st, a(m) == 0)
      a(m) = a(m) + 1
    end do
    if (sum (a) /= n .or. any (a > 1)) stop 12
  end subroutine
  subroutine limits4 (s, e, st, n)
    integer, value :: s, e, st
    integer :: n
    a = 0
    do concurrent (integer :: k = s:e:st)
      a((int (k, 8) - s) / st) = a((int (k, 8) - s) / st) + 1
    end do
    if (sum (a) /= n .or. any (a(0:n-1) /= 1)) stop 13
  end subroutine
end program
