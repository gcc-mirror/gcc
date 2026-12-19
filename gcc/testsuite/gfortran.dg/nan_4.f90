! { dg-do compile }
! { dg-options "-std=f2023" } 
! { dg-add-options ieee }
!
! PR fortran/34398.
!
! Check for invalid numbers in bit-wise BOZ transfers
!
program test
  implicit none
  real(4), parameter :: r0 = z'FFFFFFFF'
  real(4) r
  data r/z'FFFFFFFF'/
  r = z'FFFFFFFF'
end program test
