! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Verify that when instantiating a declare mapper on a pointer array
! component (lastptrcomp), the array descriptor itself is mapped 'to'
! (not decayed to 'alloc') on map-entering / target / target data
! constructs invoked with 'from' or 'alloc', while still mapping as
! 'release'/'delete' on 'target exit data'.

subroutine test_descr_map_to ()
  implicit none

  type inner_t
    integer :: x
  end type inner_t

  type outer_t
    type(inner_t), pointer :: arr(:)
  end type outer_t

  !$omp declare mapper(inner_t :: v) map(v%x)

  type(outer_t) :: p

  !$omp target map(from: p%arr(1))
    p%arr(1)%x = 1
  !$omp end target

  !$omp target map(alloc: p%arr(1))
    p%arr(1)%x = 2
  !$omp end target

  !$omp target data map(from: p%arr(1))
    block; end block
  !$omp end target data

  !$omp target enter data map(alloc: p%arr(1))

  !$omp target map(always, from: p%arr(1))
    p%arr(1)%x = 3
  !$omp end target

  !$omp target map(always, to: p%arr(1))
    p%arr(1)%x = 4
  !$omp end target

  !$omp target map(present, from: p%arr(1))
    p%arr(1)%x = 5
  !$omp end target

  !$omp target exit data map(from: p%arr(1))
  !$omp target exit data map(delete: p%arr(1))
end subroutine test_descr_map_to

! { dg-final { scan-tree-dump-times "#pragma omp target map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(from:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(alloc:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(from:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(alloc:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(always,from:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(always,to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(always,to:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(present,to:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(present,from:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(from:" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(delete:p\\.arr \\\[len: \[0-9\]+\\\]\\) map\\(delete:" 1 "original" } }
