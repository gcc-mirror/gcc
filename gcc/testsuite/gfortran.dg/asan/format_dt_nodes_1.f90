! { dg-do run }
module m
  implicit none
  integer :: nv = -1, sv = -1
  type :: t
    integer :: k
  contains
    procedure :: wf
    generic :: write(formatted) => wf
  end type
contains
  subroutine wf (dtv, unit, iotype, v_list, iostat, iomsg)
    class(t), intent(in) :: dtv
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    nv = size (v_list)
    sv = sum (v_list)
    write (unit, '(i0)', iostat=iostat, iomsg=iomsg) dtv%k
  end subroutine
end module

program main
  use m
  implicit none
  character(4000) :: fmt, line
  integer :: i

  ! A DT node past the first block of format nodes.
  fmt = '(' // repeat ('i1,', 70) // 'dt)'
  write (line, fmt) [(mod (i, 10), i = 1, 70)], t(42)
  if (line(71:72) /= '42') stop 1
  if (line(1:3) /= '123') stop 2
  if (nv /= 0) stop 3

  ! A v-list longer than 64 values.
  write (fmt, '(a,1000(i0,:,","))') '(dt(', (i, i = 1, 1000)
  fmt = trim (fmt) // '))'
  write (line, fmt) t(7)
  if (line(1:1) /= '7') stop 4
  if (nv /= 1000) stop 5
  if (sv /= 500500) stop 6
end program
