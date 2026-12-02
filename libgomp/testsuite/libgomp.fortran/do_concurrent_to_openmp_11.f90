! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=host" }
! { dg-set-target-env-var OMP_NUM_THREADS "4" }
!
! PR 128590

subroutine redefined_limit (b, m)
  implicit none
  integer :: m, b(m), i, n
  n = m
  do concurrent (i = 1:n)
    n = 7
    b(i) = i
  end do
  if (n /= 7) stop 1
end subroutine

program p
  implicit none
  integer, parameter :: m = 100000
  integer :: b(m), i, r
  do r = 1, 10
    b = 0
    call redefined_limit (b, m)
    if (any (b /= [(i, i = 1, m)])) stop 2
  end do
end program
