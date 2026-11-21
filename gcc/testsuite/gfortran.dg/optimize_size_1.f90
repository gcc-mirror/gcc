! { dg-do run }
! { dg-options "-Os" }
!
! PR 128897

program p
  implicit none
  integer :: n
  real :: a(1,3)

  n = 3
  if (n**3 /= 27) stop 1
  if (n**5 /= 243) stop 2

  a(:,1) = 10
  a(:,2) = 20
  a(:,3) = 30
  if (minloc (sum (a(:,1:3), 1), 1) /= 1) stop 3
  if (maxloc (sum (a(:,1:3), 1), 1) /= 3) stop 4
end program p
