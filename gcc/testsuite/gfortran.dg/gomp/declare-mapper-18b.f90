! { dg-do compile }

! Test that applying an explicit mapper modifier to the placeholder variable
! itself inside a declare mapper is diagnosed instead of leaving
! resolved_udm == NULL and crashing during instantiation.

subroutine test_mapper_on_placeholder ()
  implicit none

  type t
    integer :: x
  end type t

  !$omp declare mapper(m1 : t :: v) map(v%x)
  !$omp declare mapper(m2 : t :: v) map(mapper(m1), tofrom: v)  ! { dg-warning "DECLARE_MAPPER placeholder variable 'v' at .1. will be mapped with the predefined mapper not with the existing user-defined mapper 'm1' for that type \\\[-Wopenmp\\\]" }

  type(t) :: a

  !$omp target map(mapper(m2), tofrom: a)
    a%x = 1
  !$omp end target
end subroutine test_mapper_on_placeholder
