! { dg-do run }
!
! PR 129002

subroutine sub (a, r, lr)
  real :: a(16), r(16)
  real, intent(in) :: lr
  integer :: i
  associate (s => lr)
    !$acc parallel loop firstprivate(a) copyout(r)
    do i = 1, 16
      r(i) = a(i) + a(17 - i) - s
    end do
  end associate
end subroutine

program p
  real :: a(16), r(16), w(64), x
  integer :: i
  a = [(real (i), i = 1, 16)]
  call sub (a, r, 1.0)
  if (any (r /= 16.0)) stop 1

  x = 0.25
  w = 1
  associate (s => x)
    !$acc parallel loop copy(w)
    do i = 1, 64
      w(i) = w(i) - s
    end do
  end associate
  if (any (w /= 0.75)) stop 2
end program
