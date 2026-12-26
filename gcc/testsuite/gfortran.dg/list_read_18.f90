! { dg-do run }
program list_read_18
  use iso_fortran_env, only: iostat_end
  implicit none
  integer :: k, ios
  character(8) :: a(2), b(2,2)
  character(8), allocatable :: h(:)
  character(len=8,kind=4) :: a4(2)
  character(4) :: s
  logical :: l
  real :: x

  ! Reading from a zero-sized array is an end-of-file condition.
  a = '1'
  b = '1'
  a4 = 4_'1'
  allocate (h(0))
  k = -1
  l = .false.
  x = -1.0
  s = 'keep'
  read (a(1:0), *, iostat=ios) k
  if (ios /= iostat_end) stop 1
  read (a(1:2:-1), *, iostat=ios) k
  if (ios /= iostat_end) stop 2
  read (b(:,2:1), *, iostat=ios) k
  if (ios /= iostat_end) stop 3
  read (b(2:1,:), *, iostat=ios) k
  if (ios /= iostat_end) stop 4
  read (h, *, iostat=ios) k
  if (ios /= iostat_end) stop 5
  deallocate (h)
  read (a4(1:0), *, iostat=ios) k
  if (ios /= iostat_end) stop 6
  read (a(1:0), *, iostat=ios) l
  if (ios /= iostat_end) stop 7
  read (a(1:0), *, iostat=ios) x
  if (ios /= iostat_end) stop 8
  read (a(1:0), *, iostat=ios) s
  if (ios /= iostat_end) stop 9
  if (k /= -1 .or. l .or. x >= 0.0 .or. s /= 'keep') stop 10

  ! No record is needed without an item.
  read (a(1:0), *, iostat=ios)
  if (ios /= 0) stop 11

  read (a(1:0), *, end=10) k
  stop 12
10 continue

  ! The next READ is not affected.
  read (a, *, iostat=ios) k
  if (ios /= 0 .or. k /= 1) stop 13
end program
