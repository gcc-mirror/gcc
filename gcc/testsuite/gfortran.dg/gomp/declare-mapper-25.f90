! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test module-defined declare mappers that map the placeholder variable 'v'
! itself (which must use the predefined default mapper rather than triggering
! a bogus same-type mapper invocation error after USE):
! 1. Nested module-defined mappers across transitive USE (m_inner -> m_outer).
! 2. Named module mapper with map(v) alongside a user-defined default mapper.
! 3. Lexical scoping: a local mapper in the USEing scope must not hijack a
!    component mapped by an imported module mapper.

module m_inner
  implicit none
  type myvec_t
    integer :: len
    double precision, pointer :: data(:)
  end type myvec_t
  !$omp declare mapper(myvec_t :: v) map(v, v%data(:))
end module m_inner

module m_outer
  use m_inner
  implicit none
  type mypoints_t
    type(myvec_t) :: scratch
    type(myvec_t), pointer :: x(:)
  end type mypoints_t
  !$omp declare mapper(mypoints_t :: v) map(v%x(1)) map(alloc: v%scratch)
end module m_outer

module m_named
  implicit none
  type pair_t
    integer :: a, b
  end type pair_t
  !$omp declare mapper(pair_t :: v) map(tofrom: v%a)
  !$omp declare mapper(full : pair_t :: v) map(tofrom: v)
end module m_named

module m_scope
  implicit none
  type inner_t
    integer :: a, b
  end type inner_t
  type outer_t
    type(inner_t) :: sub
  end type outer_t
  ! In m_scope, inner_t has no user-defined mapper, so v%sub must use the
  ! predefined default mapper even if a USEing scope defines a mapper for it.
  !$omp declare mapper(outer_t :: v) map(tofrom: v%sub)
end module m_scope

subroutine test_nested_module_mapper ()
  use m_outer
  implicit none
  type(mypoints_t) :: p

  !$omp target map(p)
    p%scratch%len = 1
    p%x(1)%len = 2
  !$omp end target
end subroutine test_nested_module_mapper

subroutine test_named_self_map ()
  use m_named
  implicit none
  type(pair_t) :: x, y

  !$omp target map(mapper(full), tofrom: x)
    x%a = 1
    x%b = 2
  !$omp end target

  !$omp target map(tofrom: y)
    y%a = 3
  !$omp end target
end subroutine test_named_self_map

subroutine test_lexical_scope ()
  use m_scope
  implicit none
  !$omp declare mapper(inner_t :: w) map(tofrom: w%a)
  type(outer_t) :: o
  type(inner_t) :: inn

  !$omp target map(tofrom: o)
    o%sub%a = 1
    o%sub%b = 2
  !$omp end target

  !$omp target map(tofrom: inn)
    inn%a = 3
  !$omp end target
end subroutine test_lexical_scope

! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:x\\)\[\\r\\n\]" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:y\\.a\\)\[\\r\\n\]" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:o\\.sub \\\[len: 8\\\]\\)\[\\r\\n\]" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:inn\\.a\\)\[\\r\\n\]" "original" } }
