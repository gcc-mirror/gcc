! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test that specifying mapper(default) on the placeholder variable itself
! inside !$omp declare mapper emits a -Wopenmp warning noting that the
! predefined default mapper is used (not a user-defined default mapper),
! while mapper(default) on components or outside declare mapper does not warn.

module m_default_warn
  implicit none

  type t
    integer :: x, y
  end type t

  !$omp declare mapper(default : t :: v) map(tofrom: v%x)
  !$omp declare mapper(m2 : t :: v) map(mapper(default), tofrom: v)
  !$omp declare mapper(m3 : t :: v) map(mapper(default), tofrom: v%y)
  !$omp declare mapper(m4 : t :: v) map(tofrom: v)

  type t2
    integer :: a
  end type t2

  !$omp declare mapper(default : t2 :: v) map(mapper(default), tofrom: v)
end module m_default_warn

subroutine test_default_mapper_warn ()
  use m_default_warn
  implicit none
  type(t) :: s
  type(t2) :: s2
  integer :: ii

  !$omp target map(tofrom: s)
    s%x = 1
  !$omp end target

  !$omp target map(mapper(m2), tofrom: s)
    s%x = 2
  !$omp end target

  !$omp target map(mapper(m3), tofrom: s)
    s%y = 3
  !$omp end target

  !$omp target map(mapper(m4), tofrom: s)
    s%x = 4
  !$omp end target

  !$omp target map(tofrom: s2)
    s2%a = 5
  !$omp end target

  !$omp target map(mapper(default), tofrom: ii)
    ii = 6
  !$omp end target
end subroutine test_default_mapper_warn

! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:s\\.x\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:s\\.y\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:s\\)\[\\r\\n\]" 2 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:s2\\)\[\\r\\n\]" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:ii\\)\[\\r\\n\]" 1 "original" } }
