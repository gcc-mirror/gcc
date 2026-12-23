! { dg-do compile }
! { dg-options "-O0 -fopenmp -fdo-concurrent-to-openmp=host -fdump-tree-gimple" }
!
! PR 129038

subroutine s (y, r)
  implicit none
  integer, target :: y(:)
  integer :: r(3), i
  do concurrent (i = 1:3) local_init(y) shared(r)
    y = y + i
    r(i) = sum (y)
  end do
end subroutine

subroutine s2 (q, r)
  implicit none
  integer, pointer :: q(:)
  integer :: r(3), i
  associate (z => q)
    do concurrent (i = 1:3) local_init(z) shared(r)
      z = z + i
      r(i) = sum (z)
    end do
  end associate
end subroutine

! { dg-final { scan-tree-dump-times "#pragma omp simd" 2 "gimple" } }
! { dg-final { scan-tree-dump-not "private\\(\[yz\]\\)" "gimple" } }
