! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  integer :: a(100)
end module m

subroutine rename (b, n)
  use m, only: la => a
  integer :: n, b(100), i, k
  k = 3
  do concurrent (i = 1:n)
    b(i) = la(i) + k
  end do
end subroutine rename

! The presence of b and la is checked, not that of the firstprivate k.
! { dg-final { scan-tree-dump-times "omp_target_is_present" 2 "original" } }
! { dg-final { scan-tree-dump-times "__builtin_omp_get_default_device \\(\\) != __builtin_omp_get_initial_device \\(\\)" 1 "original" } }
