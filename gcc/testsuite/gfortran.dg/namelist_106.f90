! { dg-do run }
program namelist_106
  implicit none
  integer :: k, n, ios
  character(24) :: s, a(6), b(2,3)
  character(400) :: m
  namelist /nm/ k, n

  ! The line number starts again at 1 for each READ.
  s = '1'
  read (s, *, iostat=ios) k, n
  if (ios >= 0) stop 1
  s = '&nm k = 1x n = 2 /'
  read (s, nml=nm, iostat=ios, iomsg=m)
  call check ('at line 1, column 11', s)

  ! The text comes from the right element of an array section.
  a = 'unused'
  a(1) = '&nm'
  a(3) = ' n = 2x'
  a(5) = '/'
  read (a(1:5:2), nml=nm, iostat=ios, iomsg=m)
  call check ('at line 2, column 7', a(3))

  a = 'unused'
  a(6) = '&nm'
  a(5) = ' n = 2x'
  a(4) = '/'
  read (a(6:1:-1), nml=nm, iostat=ios, iomsg=m)
  call check ('at line 2, column 7', a(5))

  b(2,1) = '&nm'
  b(1,1) = ' k = 1'
  b(2,2) = ' n = 2x'
  b(1,2) = '/'
  b(:,3) = 'unused'
  read (b(2:1:-1,:), nml=nm, iostat=ios, iomsg=m)
  call check ('at line 3, column 7', b(2,2))
contains
  subroutine check (pos, text)
    character(*), intent(in) :: pos, text
    if (ios <= 0) stop 2
    if (index (m, pos // new_line ('a') // text // new_line ('a')) == 0) then
      print '(a)', trim (m)
      stop 3
    end if
  end subroutine
end program
