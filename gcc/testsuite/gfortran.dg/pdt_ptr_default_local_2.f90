! { dg-do run }
!
! PR fortran/82173
!
! A local variable of a PDT with a CLASS pointer to a PDT component, or with
! a deferred-shape array pointer to a PDT component, both default-initialized
! to => null (), must have the pointer disassociated.
module m_pdt_ptr_default_local_2
  type :: node(n)
    integer, len :: n = 3
    integer :: v = 1
    class(node(n)), pointer :: next => null ()
  end type
  type :: anode(n)
    integer, len :: n = 3
    integer :: v = 1
    type(anode(n)), pointer :: kids(:) => null ()
  end type
end module

program p
  use m_pdt_ptr_default_local_2
  call s
contains
  subroutine s
    type(node(3)) :: a
    type(anode(3)) :: b
    if (associated (a%next)) stop 1
    if (associated (b%kids)) stop 2
    if (a%v /= 1 .or. b%v /= 1) stop 3
  end subroutine
end program
