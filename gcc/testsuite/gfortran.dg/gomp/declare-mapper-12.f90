! { dg-additional-options "-fdump-tree-original" }
module m
  implicit none
  private
  type t
    integer :: x, z
  end type t
  type t2
 !  private
    type(t) :: y
  end type t2
  public :: t2
  !$omp declare mapper(  type ( t ) :: v) map(v%x)
end module m

module m2
  use m, only: t2
  implicit none
  type type
    integer :: q
  end type type
  !$omp declare mapper(my: type(t2) :: v) map(v%y)
  !$omp declare mapper(my :type(type) :: v) map(v%q)
end module m2

subroutine sub
  use m2
  implicit none
  type(type) :: typevar
  !$omp target exit data map(mapper( my ), from: typevar)
end


use m
implicit none
type(t2) :: var
! Shall honor mapper
!$omp target enter data map(mapper(default), to: var%y)

end

! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(from:typevar\\.q\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:var\\.y\\.x\\)" "original" } }
