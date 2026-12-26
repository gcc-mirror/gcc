! { dg-do run }
program namelist_105
  implicit none
  logical :: l(70), m
  integer :: t2, t23456789012345678901234567890, ios, k
  namelist /nm1/ l, t23456789012345678901234567890
  namelist /nm2/ m, t2

  ! Null values followed by a name that starts like a logical value.
  do k = 0, 60, 5
    l = .true.
    t23456789012345678901234567890 = 0
    open (10, status='scratch')
    write (10, '(a)') '&nm1', ' l = ' // repeat ('1*,', k) &
                      // ' t23456789012345678901234567890 = 7 /'
    rewind (10)
    read (10, nml=nm1, iostat=ios)
    if (ios /= 0) stop 1
    if (.not. all (l) .or. t23456789012345678901234567890 /= 7) stop 2
    close (10)
  end do

  ! A comment in place of the value.
  m = .true.
  t2 = 0
  open (10, status='scratch')
  write (10, '(a)') '&nm2', ' m = ! no value', ' t2 = 7', ' /'
  rewind (10)
  read (10, nml=nm2, iostat=ios)
  if (ios /= 0) stop 3
  if (.not. m .or. t2 /= 7) stop 4
  close (10)
end program
