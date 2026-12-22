! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test module write/read (.mod round-trip) of OpenMP declare mapper with
! 'storage', 'alloc', and map modifiers ('always', 'present', 'close').

module m_declare_mapper
  implicit none
  type t
    integer :: a, b, c, d, e
  end type t

  !$omp declare mapper (my_map : type(t) :: v) &
  !$omp   map(storage: v%a) map(alloc: v%b) map(always, to: v%c) &
  !$omp   map(present, from: v%d) map(close, tofrom: v%e)
end module m_declare_mapper

subroutine test_use_mapper (x)
  use m_declare_mapper
  implicit none
  type(t) :: x

  !$omp target map(mapper(my_map), tofrom: x)
  !$omp end target
end subroutine test_use_mapper

! { dg-final { scan-tree-dump {map\(alloc:x->a\)} "original" } }
! { dg-final { scan-tree-dump {map\(alloc:x->b\)} "original" } }
! { dg-final { scan-tree-dump {map\(always,to:x->c\)} "original" } }
! { dg-final { scan-tree-dump {map\(present,from:x->d\)} "original" } }
! { dg-final { scan-tree-dump {map\(tofrom:x->e\)} "original" } }
