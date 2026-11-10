! { dg-do compile }
! { dg-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! Without -fopenmp the option is ignored with a warning.

! { dg-warning "'-fdo-concurrent-to-openmp=' ignored without '-fopenmp'" "" { target *-*-* } 0 }

subroutine s (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = 1:n)
     a(i) = 0.0
  end do
end subroutine s

! { dg-final { scan-tree-dump-not "#pragma omp" "original" } }
