! { dg-do run }
!
! PR 129674

program main
  implicit none
  character(8) :: c
  integer :: k, ios
  logical :: a, b

  ! A repeated character value followed by a read error.
  open (10, status='scratch')
  write (10, '(a)') "2*'hello'"
  rewind (10)
  read (10, *, iostat=ios) c, k
  if (ios == 0) stop 1
  close (10)

  ! A null value for a logical item.
  open (10, status='scratch')
  write (10, '(a)') 't 2*'
  rewind (10)
  read (10, *, iostat=ios) a, b
  if (ios /= 0 .or. .not. a) stop 2
  close (10)
end program
