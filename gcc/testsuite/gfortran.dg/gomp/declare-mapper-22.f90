! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test zero-sized array sections with a declare mapper (must be a no-op
! rather than prepending AR_SECTION/AR_FULL before component refs) and nested
! mapper instantiation under a caller iterator.

subroutine test_zero_size_and_nested_iter ()
  implicit none

  type inner_t
    integer :: x
  end type inner_t

  type outer_t
    type(inner_t) :: sub
  end type outer_t

  !$omp declare mapper(inner_t :: v) map(tofrom: v%x)
  !$omp declare mapper(outer_t :: v) map(tofrom: v%sub)

  type(inner_t) :: arr(5)
  type(inner_t) :: arr0(0)
  type(outer_t) :: oarr(4)
  integer :: k

  k = 0

  !$omp target map(tofrom: arr(2:1), k)
    k = k + 1
  !$omp end target

  !$omp target map(tofrom: arr0(:), k)
    k = k + 1
  !$omp end target

  !$omp target map(iterator(i=1:4), tofrom: oarr(i))
    oarr(1)%sub%x = 1
  !$omp end target
end subroutine test_zero_size_and_nested_iter

! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:k\\)\[\\r\\n\]" 2 "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(iterator\\(integer\\(kind=4\\) i=1:4:1\\):tofrom:oarr\\\[.*\\\]\\.sub\\.x\\)" "original" } }
