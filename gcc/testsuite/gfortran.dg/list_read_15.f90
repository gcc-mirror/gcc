! { dg-do run }
program list_read_15
  implicit none
  integer, parameter :: n = 2000
  logical :: l(n)
  real :: x
  integer :: i, ios

  ! Repeated null values for logical items.
  l = .true.
  l(2::2) = .false.
  open (10, status='scratch')
  write (10, '(*(a))') ('1*,', i = 1, n)
  rewind (10)
  read (10, *, iostat=ios) l
  if (ios /= 0) stop 1
  if (.not. all (l(1::2)) .or. any (l(2::2))) stop 2
  close (10)

  ! A NaN with a long payload.
  open (10, status='scratch')
  write (10, '(a)') 'nan(' // repeat ('a', 3000) // ') 2.0'
  rewind (10)
  x = 1.0
  read (10, *, iostat=ios) x, x
  if (ios /= 0) stop 3
  if (x /= 2.0) stop 4
  close (10)
end program
