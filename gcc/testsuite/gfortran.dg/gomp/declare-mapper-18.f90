! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test that non-placeholder derived-type variables mapped inside a
! declare mapper properly resolve both their default mapper and explicit
! named mappers (instead of being treated as is_self_udm).

module m_self_udm
  implicit none

  type t2
    integer :: y, z
  end type t2

  !$omp declare mapper(t2 :: w) map(tofrom: w%y)
  !$omp declare mapper(m2 : t2 :: w) map(tofrom: w%z)

  type(t2) :: g_def, g_named

  type t1
    integer :: x
  end type t1

  !$omp declare mapper(t1 :: v) map(tofrom: v%x, g_def)
  !$omp declare mapper(m1 : t1 :: v) map(tofrom: v%x) map(mapper(m2), tofrom: g_named)
end module m_self_udm

subroutine test_other_var_mappers ()
  use m_self_udm
  implicit none
  type(t1) :: a

  !$omp target map(tofrom: a)
    a%x = 1
    g_def%y = 2
  !$omp end target

  !$omp target map(mapper(m1), tofrom: a)
    a%x = 3
    g_named%z = 4
  !$omp end target
end subroutine test_other_var_mappers

! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:a\\.x\\) map\\(tofrom:g_def\\.y\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:a\\.x\\) map\\(tofrom:g_named\\.z\\)" "original" } }
