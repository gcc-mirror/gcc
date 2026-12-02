! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
! PR 128590
!
! An offloaded DO CONCURRENT that calls declare target procedures, with
! an INTENT(OUT) argument defining privatized temporaries.

module m
  implicit none
contains
  pure real function scale (x)
    !$omp declare target
    real, intent(in) :: x
    scale = 2.0 * x
  end function scale

  pure subroutine split (x, hi, lo)
    !$omp declare target
    real, intent(in) :: x
    real, intent(out) :: hi, lo
    hi = aint (x)
    lo = x - hi
  end subroutine split
end module m

program main
  use m
  implicit none
  integer, parameter :: n = 5000
  integer :: i, j
  real :: a(n), b(n), c(n), h, l

  do j = 1, n
     a(j) = real(j) + 0.125
  end do

  do concurrent (i = 1:n)
     call split (scale (a(i)), h, l)
     b(i) = h
     c(i) = l
  end do
  do j = 1, n
     if (b(j) /= real(2 * j) .or. c(j) /= 0.25) stop 1
  end do
end program main
