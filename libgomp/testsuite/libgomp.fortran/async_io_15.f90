! { dg-do run { target *-*-linux* } }
!
! PR 129672
program main
  implicit none
  integer, parameter :: n = 500000
  real, asynchronous :: a(n)
  integer :: ios
  character(80) :: msg
  a = 1.0
  open (10, file='/dev/full', form='unformatted', access='stream', &
        asynchronous='yes', action='write')
  write (10, asynchronous='yes') a
  wait (10, iostat=ios, iomsg=msg)
  if (ios == 0) stop 1
  if (msg /= "No space left on device") stop 2
end program main
