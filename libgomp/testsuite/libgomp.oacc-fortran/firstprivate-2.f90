! { dg-do run }
!
! PR 129003

subroutine sub (a, r)
  real :: a(16), r(16)
  integer :: i
  !$acc parallel loop firstprivate(a) copyout(r)
  do i = 1, 16
    r(i) = a(i) + a(17 - i)
  end do
end subroutine

program p
  real :: a(16), r(16)
  integer :: i
  a = [(real (i), i = 1, 16)]
  call sub (a, r)
  if (any (r /= 17.0)) stop 1
end program
