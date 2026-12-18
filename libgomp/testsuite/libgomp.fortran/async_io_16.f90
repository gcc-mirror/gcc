! { dg-do run }
!
! PR 129671
program main
  implicit none
  integer, parameter :: n = 500
  character(*), parameter :: fmt = '(20(i6,1x))'
  integer, asynchronous :: b(20,n)
  integer :: c(20,n), i, j
  c = reshape ([((i*j, i=1,20), j=1,n)], [20,n])
  b = c
  open (10, file='async_io_16.dat', form='formatted', &
        asynchronous='yes', status='replace')
  do j = 1, n
    write (10, fmt, asynchronous='yes') b(:,j)
  end do
  rewind (10)
  b = 0
  do j = 1, n
    read (10, fmt, asynchronous='yes') b(:,j)
  end do
  wait (10)
  if (any (b /= c)) stop 1
  ! These formats share a slot in the format cache.
  rewind (10)
  do j = 1, n
    if (mod (j, 97) == 0) then
      write (10, '(20(i6,1X))') b(:,j)
    else if (mod (j, 2) == 0) then
      write (10, fmt, asynchronous='yes') b(:,j)
    else
      write (10, '(20(I6,1X))', asynchronous='yes') b(:,j)
    end if
  end do
  rewind (10)
  b = 0
  do j = 1, n
    read (10, fmt, asynchronous='yes') b(:,j)
  end do
  wait (10)
  if (any (b /= c)) stop 2
  close (10, status='delete')
end program main
