! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test OMP_MAP_REF_PTR handling for pointer/allocatable components when
! instantiating a user-defined mapper, including target, target data,
! target enter data, target exit data (from and delete), and nested
! component truncation (p%ptr%sub -> p%ptr).

subroutine test_ref_ptr ()
  implicit none

  type inner_t
    integer :: x
  end type inner_t

  type mid_t
    type(inner_t) :: sub
  end type mid_t

  type outer_t
    type(inner_t), pointer :: arr(:)
    type(inner_t), allocatable :: aarr(:)
    type(mid_t), pointer :: ptr
  end type outer_t

  !$omp declare mapper(inner_t :: v) map(v%x)

  type(outer_t) :: p

  !$omp target map(p%arr(1))
    p%arr(1)%x = 1
  !$omp end target

  !$omp target data map(p%arr(1))
    block; end block
  !$omp end target data

  !$omp target enter data map(to: p%arr(1))
  !$omp target exit data map(from: p%arr(1))
  !$omp target exit data map(delete: p%arr(1))

  !$omp target map(p%aarr(1))  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }
    p%aarr(1)%x = 2
  !$omp end target

  !$omp target map(p%ptr%sub)
    p%ptr%sub%x = 3
  !$omp end target
end subroutine test_ref_ptr

! { dg-final { scan-tree-dump "#pragma omp target map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target data map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:p\\.arr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(release:p\\.arr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(delete:p\\.arr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(to:p\\.aarr \\\[len: \[0-9\]+\\\]\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(alloc:p\\.ptr \\\[len: \[0-9\]+\\\]\\) map\\(tofrom:p\\.ptr->sub\\.x\\)" "original" } }
