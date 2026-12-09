! { dg-do run }
! { dg-additional-options "-fdump-tree-original" }
!
! Array components of array elements are passed to the I/O library by
! descriptor, like components of a scalar.

program p
  implicit none
  type t
     real(8), allocatable :: a(:,:)
     integer :: fx(3,4)
     complex, allocatable :: z(:)
  end type t
  type(t) :: f(2), s
  real(8) :: ra(3,4), rc(3)
  integer :: ri(3,4), i, j, k
  complex :: rz(5)

  k = 2
  allocate (f(k)%a(3,4), f(k)%z(5), s%a(3,4))
  do j = 1, 4
     do i = 1, 3
        f(k)%a(i,j) = 10 * i + j
        f(k)%fx(i,j) = 100 * i + j
     end do
  end do
  f(k)%z = [(cmplx (i, -i), i = 1, 5)]
  s%a = -f(k)%a

  open (10, form='unformatted', status='scratch')
  write (10) f(k)%a
  write (10) f(k)%fx, f(k)%z
  write (10) f(k)%a(:,3)
  write (10) s%a
  rewind (10)
  read (10) ra
  if (any (ra /= f(k)%a)) stop 1
  read (10) ri, rz
  if (any (ri /= f(k)%fx) .or. any (rz /= f(k)%z)) stop 2
  read (10) rc
  if (any (rc /= f(k)%a(:,3))) stop 3
  rewind (10)
  f(k)%a = 0
  f(k)%fx = 0
  read (10) f(k)%a
  read (10) f(k)%fx
  if (any (ra /= f(k)%a) .or. any (ri /= f(k)%fx)) stop 4
  close (10)
end program p

! { dg-final { scan-tree-dump-not "_gfortran_transfer_real" "original" } }
! { dg-final { scan-tree-dump-not "_gfortran_transfer_integer" "original" } }
! { dg-final { scan-tree-dump-not "_gfortran_transfer_complex" "original" } }
