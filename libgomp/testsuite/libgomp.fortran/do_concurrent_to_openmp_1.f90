! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=host" }
! PR 128590
!
! Results of DO CONCURRENT constructs lowered to OpenMP loops, including
! an index-name that shadows an outer variable, which the construct must
! leave unchanged (F2018 19.4).

program main
  implicit none
  integer, parameter :: n = 1000, m = 37
  integer :: i, j
  real :: a(n), b(n), c(m,m)

  do i = 1, n
     a(i) = real(i) - 500.0
  end do

  i = -7
  do concurrent (i = 1:n)
     b(i) = 2.0 * a(i)
  end do
  if (i /= -7) stop 1
  do j = 1, n
     if (b(j) /= 2.0 * a(j)) stop 2
  end do

  i = -7
  j = -8
  do concurrent (i = 1:m, j = 1:m)
     c(i,j) = real(100 * i + j)
  end do
  if (i /= -7 .or. j /= -8) stop 3
  do j = 1, m
     do i = 1, m
        if (c(i,j) /= real(100 * i + j)) stop 4
     end do
  end do

  b = -1.0
  do concurrent (i = n:1:-3)
     b(i) = real(i)
  end do
  do j = 1, n
     if (mod(n - j, 3) == 0) then
        if (b(j) /= real(j)) stop 5
     else if (b(j) /= -1.0) then
        stop 6
     end if
  end do

  b = 0.0
  do concurrent (i = 1:n)
     if (a(i) < 0.0) cycle
     b(i) = sqrt (a(i))
  end do
  do j = 1, n
     if (a(j) < 0.0) then
        if (b(j) /= 0.0) stop 7
     else if (abs (b(j) - sqrt (a(j))) > 1.0e-5) then
        stop 8
     end if
  end do

  b = 0.0
  do concurrent (integer(8) :: k = 1:n)
     b(k) = real(k)
  end do
  do j = 1, n
     if (b(j) /= real(j)) stop 9
  end do
end program main
