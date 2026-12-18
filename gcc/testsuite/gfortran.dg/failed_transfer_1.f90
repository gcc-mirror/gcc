! { dg-do run }
!
! PR 129673

program main
  implicit none
  integer :: ios, i, k, a = 5
  character(3) :: dec = 'bad'
  namelist /g/ a

  open (10, status='scratch')
  write (10, '(i3)') 1, 2, 3
  rewind (10)
  read (10, '(i3)') k

  ! A WRITE that fails before any transfer leaves the records after it.
  write (10, '(i3)', decimal=dec, iostat=ios) 9
  if (ios == 0) stop 1
  write (10, nml=g, decimal=dec, iostat=ios)
  if (ios == 0) stop 2
  rewind (10)
  do i = 1, 3
    read (10, '(i3)', iostat=ios) k
    if (ios /= 0 .or. k /= i) stop 3
  end do
  close (10)

  ! A namelist READ that fails assigns nothing.
  open (10, status='scratch')
  write (10, '(a)') '&g a=7 /'
  rewind (10)
  read (10, nml=g, decimal=dec, iostat=ios)
  if (ios == 0) stop 4
  if (a /= 5) stop 5
  close (10)
end program
