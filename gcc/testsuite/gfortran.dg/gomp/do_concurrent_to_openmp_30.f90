! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
contains
  subroutine called_in_target (a, n)
    integer :: n, i
    real :: a(n)
    do concurrent (i = 1:n)
      a(i) = a(i) + i
    end do
  end subroutine

  subroutine elsewhere (a, n)
    integer :: n, i
    real :: a(n)
    do concurrent (i = 1:n)
      a(i) = 2.0 * a(i)
    end do
  end subroutine
end module m

program p
  use m
  implicit none
  real :: a(100)
  a = 0.0
  !$omp target map(tofrom: a)
  call called_in_target (a, 100)
  !$omp end target
  call elsewhere (a, 100)
end program p

! { dg-final { scan-tree-dump-times "if \\(OMP_TARGET_DEVICE_MATCHES <0, host\\)> != 0\\)" 2 "original" } }
