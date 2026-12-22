! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

module m
  implicit none
  private
  type t
    integer :: x, z
  end type t
  type t2
 !   private  ! Note: Will lead to an error because 'var%y%x' is private
    type(t) :: y
  end type t2
  public :: t2
  !$omp declare mapper(t :: v) map(v%x)
end module m

use m
implicit none
type(t2) :: var
! Shall honor mapper
!$omp target enter data map(var%y)
end

! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:var.y.x\\)" "original" } }
