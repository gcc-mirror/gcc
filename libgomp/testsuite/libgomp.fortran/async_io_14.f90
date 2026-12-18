! { dg-do run }
!
! PR 129673
program main
  implicit none
  integer, asynchronous :: b(100), s
  integer :: i, mode, ios, id
  do mode = 1, 8
    open (10, file='async_io_14.dat', form='unformatted', &
          asynchronous='yes', status='replace')
    do i = 1, 5
      write (10) i
    end do
    rewind (10)
    ! Too long for the first record.
    read (10, asynchronous='yes') b
    ios = 0
    select case (mode)
    case (1)
      do while (ios == 0)
        read (10, asynchronous='yes', iostat=ios) s
      end do
    case (2)
      do while (ios == 0)
        read (10, asynchronous='yes', id=id, iostat=ios) s, b(1:1)
      end do
      wait (10, id=id)
    case (3)
      wait (10, iostat=ios)
    case (4)
      backspace (10, iostat=ios)
    case (5)
      rewind (10, iostat=ios)
    case (6)
      endfile (10, iostat=ios)
    case (7)
      flush (10, iostat=ios)
    case (8)
      close (10, iostat=ios)
    end select
    if (ios == 0) stop 1
    ! The error is reported once, and the unit is usable and positioned
    ! after the record that failed.
    wait (10, iostat=ios)
    if (ios /= 0) stop 2
    read (10, asynchronous='yes') s
    wait (10)
    if (s /= 2) stop 3
    close (10, status='delete')
  end do
end program main
