! { dg-do compile }
! { dg-additional-options "-std=f2003" }
!
! PR fortran/129583 - F2008 enhancements for BOZ literal constants;
!                     check generally invalid type-specs with BOZ

program p
  implicit none
  integer :: k
  real    :: x
  data x/z'01'/ ! { dg-error "assignment to a REAL variable" }
  data k/z'02'/

  print *, [ complex   :: z'01' ] ! { dg-error "Cannot convert BOZ" }
  print *, [ logical   :: z'01' ] ! { dg-error "Cannot convert BOZ" }
  print *, [ character :: z'01' ] ! { dg-error "Cannot convert BOZ" }

  print *, [ complex   :: z'01' ] == 0      ! { dg-error "Cannot convert BOZ" }
  print *, [ logical   :: z'01' ] == .true. ! { dg-error "Cannot convert BOZ" }
  print *, [ character :: z'01' ] == "A"    ! { dg-error "Cannot convert BOZ" }
end program
