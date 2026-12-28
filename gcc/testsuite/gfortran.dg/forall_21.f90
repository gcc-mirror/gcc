! { dg-do run }
!
! PR 129374

program main
  implicit none
  integer, parameter :: n = 200
  integer :: a(n,n), b(n,n), i, j
  a = 0
  b = 0
  forall (i = 1:n)
    forall (j = 1:i, mod (i + j, 2) == 0) a(j,i) = i + j
  end forall
  do i = 1, n
    do j = 1, i
      if (mod (i + j, 2) == 0) b(j,i) = i + j
    end do
  end do
  if (any (a /= b)) stop 1

  ! The start and the stride depend on the outer index, too.
  a = 0
  b = 0
  forall (i = 1:n)
    forall (j = n+1-i:n:i, a(j,i) == 0) a(j,i) = 1
  end forall
  do i = 1, n
    do j = n + 1 - i, n, i
      b(j,i) = 1
    end do
  end do
  if (any (a /= b)) stop 2

  ! A temporary for the assignment, and a third level.
  a = reshape ([(i, i = 1, n * n)], [n, n])
  b = a
  forall (i = 1:n)
    forall (j = 1:i, a(j,i) > n) a(j,i) = a(i+1-j,i)
  end forall
  do i = 2, n
    b(1:i,i) = b(i:1:-1,i)
  end do
  if (any (a /= b)) stop 3
end program
