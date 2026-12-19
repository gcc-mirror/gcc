! { dg-do compile }
! { dg-options "-fcoarray=single" }
! F2023 C825 forbids a pointer with a coarray potential subobject component,
! but not an allocatable one.  C826 allows the ALLOCATABLE attribute.
module mv
  type :: t
    integer :: i
    integer, allocatable :: b[:]
  end type
  type(t), allocatable :: mt
contains
  subroutine s()
    type(t), allocatable :: v
    class(t), allocatable :: w
    type(t), allocatable :: va(:)
    allocate (v)
    allocate (w, source=t(1, null()))
  end subroutine
  subroutine p()
    type(t), pointer :: q          ! { dg-error "shall be a nonpointer" }
  end subroutine
end module
