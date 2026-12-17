! { dg-do run }
!
! PR fortran/82173
!
! A local variable of a PDT whose component is a pointer to a PDT, with a
! default initialization of => null (), must have that pointer disassociated.
! Recursive pointer components are the case that failed.
module m_pdt_ptr_default_local_1
  type :: node(n)
    integer, len :: n = 3
    real :: v(n)
    type(node(n)), pointer :: next => null ()
  end type
  type :: holder(n)
    integer, len :: n = 3
    type(node(n)), pointer :: p => null ()
  end type
end module

program p
  use m_pdt_ptr_default_local_1
  call dirty
  call s
contains
  ! Fill the stack with nonzero bytes, so that an uninitialized pointer in s
  ! cannot pass the test by being zero.
  subroutine dirty
    integer :: junk(1000)
    junk = -1
    if (junk(1000) /= -1) stop 4
  end subroutine
  subroutine s
    type(node(3)), target :: a, b
    type(holder(3)) :: h
    integer :: count
    a%next => b
    count = 0
    if (associated (b%next)) stop 1
    if (associated (h%p)) stop 2
    if (associated (a%next, b)) count = count + 1
    if (count /= 1) stop 3
  end subroutine
end program
