! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

program p
  implicit none
  integer, parameter :: wp = max (selected_real_kind (precision (0.0_8) + 1), 8)
  real(wp) :: x(1000)
  integer(1) :: s
  integer(2) :: m
  integer :: i
  s = 0
  m = 0
  do concurrent (i = 1:1000) reduce(+:s) reduce(ior:m)
    s = s + int (merge (1, 0, i <= 100), 1)
    m = ior (m, int (merge (5, 0, i == 7), 2))
  end do
  if (s /= 100 .or. m /= 5) stop 1
  do concurrent (i = 1:1000)
    x(i) = i
  end do
  if (any (x /= [(i, i = 1, 1000)])) stop 2
end program
