! { dg-do run }
!
! PR 129674
module m
  implicit none
  type :: t
    integer :: k = 0
  contains
    procedure :: wf, rf
    generic :: write(formatted) => wf
    generic :: read(formatted) => rf
  end type
contains
  subroutine wf (dtv, unit, iotype, v_list, iostat, iomsg)
    class(t), intent(in) :: dtv
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    write (unit, '(i0)', iostat=iostat, iomsg=iomsg) dtv%k
  end subroutine
  subroutine rf (dtv, unit, iotype, v_list, iostat, iomsg)
    class(t), intent(inout) :: dtv
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    read (unit, *, iostat=iostat, iomsg=iomsg) dtv%k
  end subroutine
end module

program main
  use m
  implicit none
  type(t) :: x
  integer :: i, ios, id
  namelist /nm/ i, x
  open (10, status='scratch', asynchronous='yes')
  i = 1
  x%k = 42
  write (10, nml=nm, asynchronous='yes', id=id, iostat=ios)
  if (ios /= 0) stop 1
  wait (10, id=id, iostat=ios)
  if (ios /= 0) stop 2
  rewind (10)
  i = 0
  x%k = 0
  read (10, nml=nm, asynchronous='yes', iostat=ios)
  if (ios /= 0) stop 3
  wait (10, iostat=ios)
  if (ios /= 0) stop 4
  if (i /= 1 .or. x%k /= 42) stop 5
  close (10)
end program
