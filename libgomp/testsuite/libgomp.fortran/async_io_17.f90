! { dg-do run }
!
! PR 128722
program async_io_17
  implicit none
  type t
    integer, pointer :: p(:)
  end type
  integer, target :: a(10), d(10)
  integer, pointer :: p(:)
  type(t) :: h
  integer :: c(10), b(9), v(3) = [9, 2, 5]
  p => a
  h%p => d
  open (10, file='async_io_17.dat', asynchronous='yes', &
        form='unformatted', access='stream', status='replace')
  write (10) [1, 2, 3, 4, 5, 6, 7, 8, 9]
  rewind (10)
  a = 0
  c = 0
  d = 0
  read (10, asynchronous='yes') p(v)
  read (10, asynchronous='yes') h%p(v)
  read (10, asynchronous='yes') c(v)
  wait (10)
  if (any (a(v) /= [1, 2, 3]) .or. any (d(v) /= [4, 5, 6]) &
      .or. any (c(v) /= [7, 8, 9])) stop 1
  if (sum (a) + sum (d) + sum (c) /= 45) stop 2
  rewind (10)
  a(v) = [11, 12, 13]
  d(v) = [14, 15, 16]
  c(v) = [17, 18, 19]
  write (10, asynchronous='yes') p(v)
  write (10, asynchronous='yes') h%p(v)
  write (10, asynchronous='yes') c(v)
  wait (10)
  rewind (10)
  read (10) b
  if (any (b /= [11, 12, 13, 14, 15, 16, 17, 18, 19])) stop 3
  close (10, status='delete')
end program
