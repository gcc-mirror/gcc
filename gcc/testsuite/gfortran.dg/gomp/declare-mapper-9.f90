! { dg-additional-options "-fdump-tree-original" }

module m
implicit none
type t
  integer :: x
  integer :: y
  integer :: z
end type t
!$omp declare mapper(t :: s) map(s%x)
!$omp declare mapper(other : t :: s) map(s%y)
end

use m
implicit none
type(t) :: var

!$omp declare mapper(local : t :: s) map(s%y, s%x)

!$omp target map(mapper(default), from : var)
  var%x = 5
!$omp end target
!$omp target map(mapper(other), from : var)
  var%y = 5
!$omp end target
!$omp target map(mapper(local), tofrom : var)
  var%x = var%x + var%y
!$omp end target
end

! { dg-final { scan-tree-dump "#pragma omp target map\\(from:var\\.x\\)\[\\n\\r\]" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(from:var\\.y\\)\[\\n\\r\]" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target map\\(tofrom:var\\.y\\) map\\(tofrom:var\\.x\\)\[\\n\\r\]" "original" } }
