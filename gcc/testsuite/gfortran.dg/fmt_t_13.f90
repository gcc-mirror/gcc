! { dg-do run }
program fmt_t_13
  implicit none
  integer :: n(6), u
  character(6) :: r = '  1  2'

  ! Padding blanks do not advance the position seen by TL.
  read (r, '(3I3,TL6,3I3)') n
  if (any (n /= [1, 2, 0, 1, 2, 0])) stop 1
  read (r, '(4I3,TL9,2I3)') n
  if (any (n /= [1, 2, 0, 0, 1, 2])) stop 2

  open (newunit=u, file='fmt_t_13.dat', status='replace')
  write (u, '(A)') r
  rewind (u)
  read (u, '(3I3,TL6,3I3)') n
  if (any (n /= [1, 2, 0, 1, 2, 0])) stop 3
  rewind (u)
  read (u, '(4I3,TL9,2I3)') n
  if (any (n /= [1, 2, 0, 0, 1, 2])) stop 4
  close (u, status='delete')
end program
