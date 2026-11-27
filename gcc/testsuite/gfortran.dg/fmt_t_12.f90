! { dg-do run }
program fmt_t_12
  implicit none
  character(20), parameter :: fmts(9) = [character(20) :: &
       '(5I3,T1,I3)', '(5I3,T4,I3)', '(3I3,TL6,3I3)', '(2I3,TL6,4I3)', &
       '(I3,TL3,5I3)', '(2I3,T30,TL27,4I3)', '(4I3,TL9,2I3)', &
       '(I3,10X,TL10,5I3)', '(I3,T20,TL16,5I3)']
  integer, parameter :: want(6,9) = reshape ([ &
       1, 2, 0, 0, 0, 1,   1, 2, 0, 0, 0, 2,   1, 2, 0, 1, 2, 0, &
       1, 2, 1, 2, 0, 0,   1, 1, 2, 0, 0, 0,   1, 2, 1, 2, 0, 0, &
       1, 2, 0, 0, 1, 2,   1, 2, 0, 0, 0, 0,   1, 2, 0, 0, 0, 0], [6, 9])
  character(6) :: r = '  1  2'
  character(2) :: t
  character(10) :: s
  integer :: u, n(6), k, a, b, p, eol, m

  do k = 1, size (fmts)
    read (r, fmts(k)) n
    if (any (n /= want(:,k))) stop 1
  end do

  do m = 1, 3
    eol = merge (2, 1, m == 3)
    t = merge (achar(10)//' ', achar(13)//achar(10), eol == 1)
    open (newunit=u, file='fmt_t_12.dat', access='stream', &
          form='unformatted', status='replace')
    write (u) '  1  2'//t(1:eol)//'  3'//t(1:eol)
    close (u)
    open (newunit=u, file='fmt_t_12.dat', access=merge ('sequential', &
          'stream    ', m == 1), form='formatted', status='old')
    do k = 1, size (fmts)
      rewind (u)
      read (u, fmts(k)) n
      if (any (n /= want(:,k))) stop 2
      if (m > 1) then
        inquire (u, pos=p)
        if (p /= 7 + eol) stop 3
      end if
      read (u, '(A)') s
      if (s /= '  3') stop 4
    end do
    if (m > 1) then
      rewind (u)
      read (u, '(I3)', advance='no') a
      read (u, '(T1,I3)') b
      if (a /= 1 .or. b /= 2) stop 5
      rewind (u)
      read (u, '(I3)', advance='no') a
      read (u, '(T4,I3)') b
      if (b /= 0) stop 6
    end if
    close (u, status='delete')
  end do
end program
