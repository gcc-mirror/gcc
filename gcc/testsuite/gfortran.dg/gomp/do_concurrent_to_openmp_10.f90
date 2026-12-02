! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! A masked DO CONCURRENT is lowered to OpenMP with the mask evaluated at
! the start of each iteration, which is equivalent to evaluating it for
! all index values first (F2018 11.1.7.4.2) only if the body defines
! nothing that the mask references.

module m
  implicit none
contains
  pure logical function positive (x)
    real, intent(in) :: x
    positive = x > 0.0
  end function positive
end module m

subroutine masked (a, b, n)
  integer :: n, i, j
  real :: a(n,n), b(n,n)
  do concurrent (i = 1:n, j = 1:n, a(i,j) > 0.0 .and. i /= j)
     b(i,j) = sqrt (a(i,j))
  end do
end subroutine masked

subroutine mask_reads_body_def (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = 1:n-1, a(i+1) > 0.0)
     a(i) = -a(i)
  end do
end subroutine mask_reads_body_def

subroutine mask_reads_reduce (a, n, s)
  integer :: n, i
  real :: a(n), s
  do concurrent (i = 1:n, s < 100.0) reduce(+:s)
     s = s + a(i)
  end do
end subroutine mask_reads_reduce

subroutine mask_calls (a, b, n)
  use m
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n, positive (a(i)))
     b(i) = a(i)
  end do
end subroutine mask_calls

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
! { dg-final { scan-tree-dump-times "collapse\\(2\\)" 2 "original" } }
