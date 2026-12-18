! { dg-do run }
!
! PR 128796

program main
  implicit none
  integer, parameter :: n = 64
  real(8) :: b(1,n), a(4,1,n/4), c(4,3,n/4), v(n), w(3*n), x(1,1,1)
  character(2) :: s(3,4), t(12)
  character(80) :: line
  integer :: i, ios

  b = reshape ([(real (i, 8), i = 1, n)], [1, n])
  a = reshape ([(real (i, 8), i = 1, n)], [4, 1, n/4])
  c = reshape ([(real (i, 8), i = 1, 3*n)], [4, 3, n/4])
  x = 7

  open (10, form='unformatted', status='scratch')
  write (10) b
  write (10) a
  write (10) c(:,2,:)
  write (10) c(:,:,n/4:1:-1)
  write (10) x
  rewind (10)
  read (10) v
  if (any (v /= [(real (i, 8), i = 1, n)])) stop 1
  read (10) v
  if (any (v /= [(real (i, 8), i = 1, n)])) stop 2
  read (10) v
  if (any (v /= reshape (c(:,2,:), [n]))) stop 3
  read (10) w
  if (any (w /= reshape (c(:,:,n/4:1:-1), [3*n]))) stop 4
  read (10) v(1)
  if (v(1) /= 7) stop 5

  rewind (10)
  b = 0
  a = 0
  read (10) b
  read (10) a
  if (any (reshape (b, [n]) /= [(real (i, 8), i = 1, n)])) stop 6
  if (any (reshape (a, [n]) /= [(real (i, 8), i = 1, n)])) stop 7

  ! The last record holds one element.
  read (10)
  read (10)
  read (10, iostat=ios) b
  if (ios == 0) stop 8
  close (10)

  s = reshape ([(achar (97 + i) // achar (65 + i), i = 0, 11)], [3, 4])
  write (line, '(*(a2))') s
  read (line, '(*(a2))') t
  if (any (t /= reshape (s, [12]))) stop 9
  b = reshape ([(real (i, 8), i = 1, n)], [1, n])
  write (line, '(*(f4.0))') b(1,1:8)
  if (line /= '  1.  2.  3.  4.  5.  6.  7.  8.') stop 10
end program
