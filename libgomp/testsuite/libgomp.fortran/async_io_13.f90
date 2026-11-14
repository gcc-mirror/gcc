! { dg-do run }
! PR libfortran/128720 - A synchronous READ on a unit opened with
! ASYNCHRONOUS='yes' did not advance to the next record.
program async_io_13
  implicit none
  real :: x, y, z(2)
  open (10, file='async_io_13.dat', form='unformatted', &
        asynchronous='yes', status='replace')
  write (10) 1.0, 2.0
  write (10) 3.0, 4.0
  rewind (10)
  read (10) x
  read (10) y
  if (x /= 1.0 .or. y /= 3.0) stop 1
  rewind (10)
  read (10, asynchronous='yes') z
  wait (10)
  if (any (z /= [1.0, 2.0])) stop 2
  close (10, status='delete')
end program async_io_13
