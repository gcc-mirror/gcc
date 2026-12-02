! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=host" }
! { dg-set-target-env-var OMP_NUM_THREADS "4" }
! PR 128590
!
! Variables of unspecified locality that the body of a DO CONCURRENT
! construct lowered to OpenMP defines as a whole.  A variable that only
! one iteration defines keeps that value after the construct, and one
! that no other iteration defines may be referenced with its value from
! before the construct (F2018 11.1.7.5).  Without per-thread copies with
! that semantics, the temporaries race or the values are lost.

module m
  implicit none
contains
  pure subroutine split (x, hi, lo)
    real, intent(in) :: x
    real, intent(out) :: hi, lo
    hi = aint (x)
    lo = x - hi
  end subroutine split
end module m

program main
  use m
  implicit none
  integer, parameter :: n = 10000
  integer :: i, j, k, idx
  real :: a(n), b(2*n), c(n), t, h, l, s

  do i = 1, n
     a(i) = real(i) + 0.25
  end do

  ! A temporary defined by every iteration.
  do concurrent (i = 1:n)
     t = a(i) * 2.0
     do k = 1, 3
        t = t + 1.0
     end do
     b(i) = t
  end do
  do j = 1, n
     if (b(j) /= a(j) * 2.0 + 3.0) stop 1
  end do

  ! The one iteration that defines IDX gives it its value.
  idx = -1
  do concurrent (i = 1:n)
     if (a(i) == 7777.25) idx = i
  end do
  if (idx /= 7777) stop 2

  ! No iteration defines it, so it keeps its value.
  idx = -1
  do concurrent (i = 1:n)
     if (a(i) < 0.0) idx = i
  end do
  if (idx /= -1) stop 3

  ! A single iteration may reference the value from before the construct;
  ! many may not, but an accumulation that lacks REDUCE still gets the
  ! result of the serial lowering.
  s = 10.0
  do concurrent (i = 5:5)
     s = s + a(i)
  end do
  if (s /= 10.0 + a(5)) stop 4
  s = 0.0
  do concurrent (i = 1:100)
     if (a(i) > 50.0) s = s + 1.0
  end do
  if (s /= 51.0) stop 8

  ! A single iteration defines the temporaries, so they keep their values.
  do concurrent (i = n:n)
     t = a(i)
     do k = 1, 2
        b(i) = t
     end do
  end do
  if (t /= a(n) .or. k /= 3) stop 5

  ! Without iterations, nothing defines the temporaries.
  t = -2.0
  k = -3
  do concurrent (i = 1:n-n)
     t = a(i)
     do k = 1, 2
        b(i) = t
     end do
  end do
  if (t /= -2.0 .or. k /= -3) stop 9

  ! INTENT(OUT) actual arguments define their variables.
  do concurrent (i = 1:n)
     call split (a(i), h, l)
     b(i) = h
     c(i) = l
  end do
  do j = 1, n
     if (b(j) /= real(j) .or. c(j) /= 0.25) stop 6
  end do

  ! A subscript set from an index-name.
  b = 0.0
  do concurrent (i = 1:n)
     k = 2 * i
     b(k) = a(i)
     b(k-1) = -a(i)
  end do
  do j = 1, n
     if (b(2*j) /= a(j) .or. b(2*j-1) /= -a(j)) stop 7
  end do

  ! A DO variable and a temporary defined in a BLOCK construct.
  b = 0.0
  do concurrent (i = 1:n)
     block
       do k = 1, 3
          b(i) = b(i) + a(i) * k
       end do
       t = b(i)
     end block
     c(i) = t
  end do
  do j = 1, n
     if (b(j) /= 6.0 * a(j) .or. c(j) /= b(j)) stop 10
  end do

  ! A GOTO, an EXIT from a BLOCK construct and a CYCLE skip each
  ! definition in all iterations but one.
  idx = -1
  k = -1
  j = -1
  do concurrent (i = 1:n)
     b(i) = a(i)
     if (i /= 17) goto 10
     idx = i
10   continue
     blk: block
       if (i /= 23) exit blk
       k = i
     end block blk
     if (i /= 31) cycle
     j = i
  end do
  if (idx /= 17 .or. k /= 23 .or. j /= 31) stop 11
end program main
