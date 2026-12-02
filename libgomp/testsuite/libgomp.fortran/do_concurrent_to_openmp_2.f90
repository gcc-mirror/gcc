! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=host" }
! { dg-set-target-env-var OMP_NUM_THREADS "4" }
! PR 128590
!
! Locality specs of DO CONCURRENT constructs lowered to OpenMP loops.
! LOCAL_INIT gives every iteration, not every thread, the outer value
! (F2018 11.1.7.5), and the outer LOCAL and LOCAL_INIT variables are left
! unchanged.

program main
  implicit none
  integer, parameter :: n = 1000
  integer :: i, j, scratch, seed, iacc, iand_acc, ieor_acc, expect
  integer :: seen(n)
  real :: a(n), b(n), s, p, rmax, rmin
  logical :: lall, lany

  do i = 1, n
     a(i) = real(mod(i * 7, 13)) + 1.0
  end do

  s = 10.0
  p = 1.0
  do concurrent (i = 1:20) reduce(+:s) reduce(*:p)
     s = s + a(i)
     p = p * (a(i) / a(i))
  end do
  if (s /= 10.0 + sum (a(1:20))) stop 1
  if (p /= 1.0) stop 2

  rmax = -1.0
  rmin = 100.0
  do concurrent (i = 1:n) reduce(max:rmax) reduce(min:rmin)
     rmax = max (rmax, a(i))
     rmin = min (a(i), rmin)
  end do
  if (rmax /= maxval (a) .or. rmin /= minval (a)) stop 3

  iacc = 0
  iand_acc = -1
  ieor_acc = 0
  do concurrent (i = 1:n) reduce(ior:iacc) reduce(iand:iand_acc) &
			  reduce(ieor:ieor_acc)
     iacc = ior (iacc, i)
     iand_acc = iand (iand_acc, i + 1024)
     ieor_acc = ieor (ieor_acc, i)
  end do
  expect = 0
  do i = 1, n
     expect = ieor (expect, i)
  end do
  if (iacc /= 1023 .or. iand_acc /= 1024 .or. ieor_acc /= expect) stop 4

  lall = .true.
  lany = .false.
  do concurrent (i = 1:n) reduce(.and.:lall) reduce(.or.:lany)
     lall = lall .and. (a(i) > 0.0)
     lany = lany .or. (a(i) > 13.0)
  end do
  if (.not. lall .or. lany) stop 5

  scratch = -1
  seed = 7
  do concurrent (i = 1:n) local(scratch) local_init(seed) shared(seen)
     scratch = 2 * i
     seen(i) = seed + scratch
     seed = seed + 1000
  end do
  if (scratch /= -1 .or. seed /= 7) stop 6
  do j = 1, n
     if (seen(j) /= 7 + 2 * j) stop 7
  end do

  b = 0.0
  do concurrent (i = 1:n) local(s)
     s = a(i) * 2.0
     b(i) = s + 1.0
  end do
  do j = 1, n
     if (b(j) /= a(j) * 2.0 + 1.0) stop 8
  end do
end program main
