! { dg-do compile }
! { dg-options "-std=f2018 -fcoarray=single" }
! F2008 C525 and F2018 forbid an allocatable or dimensioned variable with a
! coarray potential subobject component.  F2023 C825 relaxes this.
module mv
  type :: t
    integer :: i
    integer, allocatable :: b[:]
  end type
contains
  subroutine s()
    type(t), allocatable :: v      ! { dg-error "shall be a nonpointer" }
    type(t) :: va(2)              ! { dg-error "shall be a nonpointer" }
  end subroutine
end module
