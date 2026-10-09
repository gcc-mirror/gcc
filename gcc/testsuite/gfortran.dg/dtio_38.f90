! { dg-do run }
!
! PR fortran/89219
!
! Test the fix for PR89219, in which a polymorphic function result in an
! output list with user defined derived type i/o caused an ICE.
!
module m
  implicit none

  type :: parent
  contains
    procedure :: to_string
    procedure :: wio
    generic :: write(formatted) => wio
  end type

  type, extends(parent) :: child
    integer :: i = 0
  contains
    procedure :: to_string => to_string_child
  end type

  type :: holder
    class(parent), pointer :: p => null()
  contains
    procedure :: get
  end type

  integer :: ncalls = 0

contains

  function to_string (this) result (str)
    class(parent), intent(in) :: this
    character(8) :: str
    str = "parent"
  end function

  function to_string_child (this) result (str)
    class(child), intent(in) :: this
    character(8) :: str
    write (str, '(a,i0)') "child", this%i
  end function

  subroutine wio (this, unit, iotype, v_list, iostat, iomsg)
    class(parent), intent(in) :: this
    integer, intent(in) :: unit
    character(*), intent(in) :: iotype
    integer, intent(in) :: v_list(:)
    integer, intent(out) :: iostat
    character(*), intent(inout) :: iomsg
    write (unit, '(a)', iostat = iostat, iomsg = iomsg) trim (this%to_string ())
  end subroutine

  function get (this) result (p)
    class(holder), intent(in) :: this
    class(parent), pointer :: p
    ncalls = ncalls + 1
    p => this%p
  end function

  function alloc_result (i) result (r)
    integer, intent(in) :: i
    class(parent), allocatable :: r
    allocate (r, source = child (i))
  end function

  function alloc_array () result (r)
    class(parent), allocatable :: r(:)
    allocate (r(2), source = [child (1), child (2)])
  end function

  subroutine write_dummy (a, buffer)
    class(parent), intent(in) :: a(:)
    character(*), intent(out) :: buffer
    write (buffer, '(2dt)') a
  end subroutine

end module

program main
  use m
  implicit none

  type(holder) :: h
  class(parent), pointer :: p
  class(parent), allocatable :: arr(:)
  character(32) :: buffer

  allocate (h%p, source = child (42))

! The pointer assignment worked before the fix.
  p => h%get ()
  write (buffer, '(dt)') p
  if (trim (buffer) /= "child42") stop 1

! A polymorphic function result used to ICE.
  write (buffer, '(dt)') h%get ()
  if (trim (buffer) /= "child42") stop 2

! The function must be evaluated exactly once.
  if (ncalls /= 2) stop 3

! Likewise for an allocatable result.
  write (buffer, '(dt)') alloc_result (7)
  if (trim (buffer) /= "child7") stop 4

! List directed output takes the same path.
  write (buffer, *) h%get ()
  if (trim (adjustl (buffer)) /= "child42") stop 5

! A parenthesized function result.
  write (buffer, '(dt)') (h%get ())
  if (trim (buffer) /= "child42") stop 6

! An array valued result must keep the dynamic type of its elements.
  write (buffer, '(2dt)') alloc_array ()
  if (trim (buffer) /= "child1child2") stop 7

! Likewise for an assumed-shape dummy.
  allocate (arr(2), source = [child (3), child (4)])
  call write_dummy (arr, buffer)
  if (trim (buffer) /= "child3child4") stop 8

  deallocate (h%p)
end program
