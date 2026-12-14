! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
! { dg-additional-options "-foffload-options=nvptx-none=-latomic" { target offload_target_nvptx } }
! PR 128590
!
! DO CONCURRENT constructs lowered to offloaded OpenMP loops.  Results
! must not depend, beyond rounding, on whether the loops run on a device
! or on the host.
! A scalar that the body defines in place, here a SHARED flag and a
! character substring, must come back from the device.

module data
  implicit none
  real, allocatable :: g(:)
end module data

program main
  use data
  implicit none
  integer, parameter :: n = 100000, m = 300
  integer :: i, j, k, t
  real, allocatable :: a(:), b(:), c(:,:)
  real :: s, rmax, tmp
  logical :: flag
  character(len=64) :: str

  allocate (a(n), b(n), c(m,m), g(n))
  do i = 1, n
     a(i) = real(mod(i, 1000)) / 10.0
  end do

  do concurrent (i = 1:n)
     b(i) = 2.0 * a(i) + sqrt (a(i))
  end do
  do j = 1, n
     if (abs (b(j) - (2.0 * a(j) + sqrt (a(j)))) > 1.0e-6 * abs (b(j))) stop 1
  end do

  do concurrent (i = 1:m, j = 1:m)
     c(i,j) = real(i) - real(j)
  end do
  do j = 1, m
     do i = 1, m
        if (c(i,j) /= real(i) - real(j)) stop 2
     end do
  end do

  s = 1.0
  rmax = -1.0
  do concurrent (i = 1:1000) reduce(+:s) reduce(max:rmax)
     s = s + a(i)
     rmax = max (rmax, a(i))
  end do
  if (abs (s - (1.0 + sum (a(1:1000)))) > 1.0e-5 * s) stop 3
  if (rmax /= maxval (a(1:1000))) stop 4

  flag = .false.
  do concurrent (i = 1:n) shared(flag)
     if (a(i) > 99.85) flag = .true.
  end do
  if (.not. flag) stop 5

  t = 5
  do concurrent (i = 1:n) local(k) local_init(t)
     k = i + t
     t = -1
     b(i) = real(k)
  end do
  if (t /= 5) stop 6
  do j = 1, n
     if (b(j) /= real(j + 5)) stop 7
  end do

  do concurrent (i = n:n)
     tmp = a(i) + 1.0
     b(i) = tmp
  end do
  if (tmp /= a(n) + 1.0) stop 8

  tmp = -2.0
  k = -3
  do concurrent (i = 1:n-n)
     tmp = a(i) + 1.0
     b(i) = tmp
  end do
  if (tmp /= -2.0) stop 13

  str = ''
  do concurrent (i = 1:len (str))
     str(i:i) = achar (iachar ('a') + mod (i - 1, 26))
  end do
  if (str(1:3) /= 'abc' .or. str(27:28) /= 'ab') stop 9

  g = 0.0
  do concurrent (i = 1:n)
     g(i) = a(i)
  end do
  if (any (g /= a)) stop 10

  b = 0.0
  !$omp target data map(tofrom: b) map(to: a)
  do k = 1, 5
     do concurrent (i = 1:n)
        if (a(i) < 1.0) cycle
        b(i) = b(i) + a(i)
     end do
  end do
  !$omp end target data
  do j = 1, n
     if (a(j) < 1.0) then
        if (b(j) /= 0.0) stop 11
     else if (abs (b(j) - 5.0 * a(j)) > 1.0e-6 * b(j)) then
        stop 12
     end if
  end do

  ! The DO variable of a loop in a BLOCK construct.
  b = 0.0
  do concurrent (i = 1:n)
     block
       do k = 1, 3
          b(i) = b(i) + a(i) * k
       end do
     end block
  end do
  do j = 1, n
     if (abs (b(j) - 6.0 * a(j)) > 1.0e-6 * b(j)) stop 14
  end do

  ! Only one iteration reaches the definition after the GOTO.
  t = -1
  do concurrent (i = 1:n)
     b(i) = a(i)
     if (i /= 5) goto 20
     t = i
20   continue
  end do
  if (t /= 5) stop 15
end program main
