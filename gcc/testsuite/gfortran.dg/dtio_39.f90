! { dg-do run }
!
! PR fortran/89219
!
! Check that an allocatable polymorphic function result in an output list
! is finalized once after the transfer.
!
module m
  implicit none
  integer :: nfinal = 0

  type :: t
    integer :: i = 0
  contains
    procedure :: wio
    generic :: write(formatted) => wio
    final :: done
  end type

contains

  subroutine done (this)
    type(t), intent(inout) :: this
    nfinal = nfinal + 1
  end subroutine

  subroutine wio (this, unit, iotype, v_list, iostat, iomsg)
    class(t), intent(in) :: this
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    write (unit, '(a,i0)', iostat = iostat, iomsg = iomsg) "t", this%i
  end subroutine

  function mk (i) result (r)
    integer, intent(in) :: i
    class(t), allocatable :: r
    allocate (r)
    r%i = i
  end function

end module

program main
  use m
  implicit none
  character(16) :: buffer

  write (buffer, '(dt)') mk (5)
  if (trim (buffer) /= "t5") stop 1
  if (nfinal /= 1) stop 2

  write (buffer, '(dt)') (mk (6))
  if (trim (buffer) /= "t6") stop 3
  if (nfinal /= 2) stop 4
end program
