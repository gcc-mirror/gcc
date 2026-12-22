! { dg-additional-options "-fdump-tree-original" }
!
! Review comment 1: gfc_subst_mapper_var (gcc/fortran/openmp.cc)
!
! When a declare mapper maps an additional host/module variable (g) alongside
! its placeholder variable (v) and is invoked on a subobject (obj%sub, where
! orig_expr != NULL), the `else if (orig_expr)` branch executes even though
! dummy_var != templ_sym. This sets out_sym = g and out_expr = copy(obj%sub),
! silently failing to map g and corrupting the namelist node.

module m
  implicit none
  integer :: g = 0
  type inner_t
    integer :: x
  end type
  type outer_t
    type(inner_t) :: sub
  end type
  !$omp declare mapper(inner_t :: v) map(tofrom: v%x, g)
end module

program test_subst_mapper_var
  use m
  implicit none
  type(outer_t) :: obj

  obj%sub%x = 1
  g = 2

  !$omp target map(tofrom: obj%sub)
    obj%sub%x = obj%sub%x + 10
    g = g + 20
  !$omp end target

  if (obj%sub%x /= 11 .or. g /= 22) stop 1
end program

! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:obj.sub.x\\) map\\(tofrom:g\\)" "original" } }
