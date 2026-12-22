! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Simple module test.

module m
 implicit none
 type t
   integer :: x
 end type t
 !$omp declare mapper(t :: v) map(v)
 !$omp declare mapper(only_x : t :: y) map(y%x)

type(t) :: var2
contains
subroutine s
!$omp target enter data map(mapper(default), to: var2)
end
end module m

use m
implicit none
type(t) :: var
!$omp target enter data map(mapper(default), to: var)

!$omp target exit data map(mapper(only_x), release: var)

!$omp target map(var)
!$omp end target
end

! somewhat boring, except for 'only_x'

! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:var2\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:var\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(release:var.x\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:var\\)" "original" } }
