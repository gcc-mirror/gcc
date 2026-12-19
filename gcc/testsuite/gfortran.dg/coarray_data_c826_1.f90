! { dg-do compile }
! { dg-options "-fcoarray=single" }
! A variable with a coarray potential subobject component that is explicitly
! initialized by a DATA statement implicitly has the SAVE attribute (C826).
subroutine d()
  type t
    integer :: i
    integer, allocatable :: a[:]
  end type
  type(t) :: x
  data x%i /1/
end subroutine
