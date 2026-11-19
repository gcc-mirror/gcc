! { dg-do run }
!
! PR libfortran/128875
! A REWIND whose seek fails must not leave the unit locked.  Unit 6 is
! not seekable when standard output is a pipe or a terminal, as in the
! testsuite.  The PRINT used to fail with "Recursive I/O not allowed",
! and a further REWIND to wait forever for the lock.

program rewind_2
  implicit none
  integer :: ios

  rewind (6, iostat=ios)
  print '(a)', 'PRINT after REWIND'
  rewind (6, iostat=ios)
  rewind (6, iostat=ios)
end program rewind_2
