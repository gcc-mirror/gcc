! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! OpenMP 6 adds underscore variants to the directive names
! Check declare_mapper here

module m2
  type t
    integer :: ptr
  end type t
  !$omp declare mapper(mymapper : t :: v) map(v%ptr)
contains
  subroutine mapit(y)
    type(t) :: y
    !$omp target_enter_data map(mapper(mymapper), to: y)
  end
end

! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:y->ptr\\)" "original" } }
