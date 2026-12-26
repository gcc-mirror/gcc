! { dg-do run }
program namelist_107
  use iso_fortran_env, only: iostat_end
  implicit none
  integer :: k, ios
  character(16) :: s, a(2), b(2,2)
  character(len=16,kind=4) :: s4
  namelist /nm/ k

  ! An internal unit without the namelist group is an end-of-file condition.
  k = -1
  s = ' '
  read (s, nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 1
  s = '&other k = 1 /'
  read (s, nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 2
  s4 = 4_'! &nm k = 1 /'
  read (s4, nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 3
  a = 'no group'
  read (a, nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 4
  read (a, nml=nm, end=10)
  stop 5
10 continue

  ! So is a zero-sized array.
  a = '&nm k = 1 /'
  b = '&nm k = 1 /'
  read (a(1:0), nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 6
  read (b(2:1,:), nml=nm, iostat=ios)
  if (ios /= iostat_end) stop 7
  if (k /= -1) stop 8

  ! Text before the group is skipped.
  a(1) = 'text'
  read (a, nml=nm, iostat=ios)
  if (ios /= 0 .or. k /= 1) stop 9
end program
