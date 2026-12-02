! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
! PR 128590
!
! Masked DO CONCURRENT constructs lowered to OpenMP loops, on the device
! and on the host, compute the same as the serial lowering, including the
! one whose body defines what its mask references, which stays serial
! (F2018 11.1.7.4.2).

program main
  implicit none
  integer, parameter :: n = 300
  integer :: i, j
  real :: a(n,n), b(n,n), v(n), s

  do j = 1, n
     do i = 1, n
        a(i,j) = real(mod(i * 7 + j * 3, 11)) - 5.0
     end do
  end do

  b = -1.0
  do concurrent (i = 1:n, j = 1:n, a(i,j) > 0.0 .and. i /= j)
     b(i,j) = sqrt (a(i,j))
  end do
  do j = 1, n
     do i = 1, n
        if (a(i,j) > 0.0 .and. i /= j) then
           if (abs (b(i,j) - sqrt (a(i,j))) > 1.0e-5) stop 1
        else if (b(i,j) /= -1.0) then
           stop 2
        end if
     end do
  end do

  s = 0.0
  do concurrent (i = 1:n, a(i,1) < 0.0) reduce(+:s)
     s = s + 1.0
  end do
  if (s /= real(count (a(:,1) < 0.0))) stop 3

  ! Every mask value is fixed before any iteration negates an element.
  v = 1.0
  do concurrent (i = 1:n-1, v(i+1) > 0.0)
     v(i) = -v(i)
  end do
  if (any (v(1:n-1) /= -1.0) .or. v(n) /= 1.0) stop 4
end program main
