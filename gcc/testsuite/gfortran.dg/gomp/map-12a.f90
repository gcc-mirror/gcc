! { dg-additional-options "-Wno-deprecated-openmp" }

! This is a partial copy of map12.f90 - and can be removed
! once 'present' is supported on 'target EXIT data'.

subroutine foo
  implicit none
  integer :: a, b, b1

  !$omp target exit data map(present,delete: a) map(present,release:b) map(close present,from:b1)
  ! { dg-bogus "sorry, unimplemented: 'present' modifier on map-exiting constructs" "" { xfail *-*-* } .-1 }
  !$omp target exit data map(present,close,delete: a) map(close,present,release:b) map(close present,from:b1)
  ! { dg-bogus "sorry, unimplemented: 'present' modifier on map-exiting constructs" "" { xfail *-*-* } .-1 }
  !$omp target exit data map(present,always,delete: a) map(always,present,release:b) map(always close present,from:b1)
  ! { dg-bogus "sorry, unimplemented: 'present' modifier on map-exiting constructs" "" { xfail *-*-* } .-1 }
  !$omp target exit data map(present,always,close,delete: a) map(close,present,always,release:b) map(always close present,from:b1)
  ! { dg-bogus "sorry, unimplemented: 'present' modifier on map-exiting constructs" "" { xfail *-*-* } .-1 }
end subroutine
