! { dg-do compile }
! { dg-options "-Wtarget-lifetime" }

module m
  implicit none
  type t
    integer :: v = 0
  end type
  type s
    type(t) :: c(2)
  end type
  type ref
    type(t), pointer :: p => null ()
  end type
  type :: node
    class(node), pointer :: p => null ()
  contains
    procedure :: link_node
    generic :: assignment (=) => link_node
  end type
  interface assignment (=)
    procedure link, link_array, copy
  end interface

contains

  subroutine link (l, r)
    type(ref), intent(out) :: l
    type(t), intent(in), target :: r
    l%p => r
  end subroutine

  subroutine link_array (l, r)
    type(ref), intent(out) :: l
    type(t), intent(in), target :: r(:)
    l%p => r(1)
  end subroutine

  subroutine link_node (l, r)
    class(node), intent(inout) :: l
    class(node), intent(in), target :: r
    l%p => r
  end subroutine

  subroutine copy (l, r)
    type(t), intent(out) :: l
    type(ref), value, target :: r
    l%v = r%p%v
  end subroutine

  function f () result (r)
    type(t) :: r
  end function
end module

program p
  use m
  implicit none
  type(t), target :: x
  type(t), pointer :: q
  type(t) :: y
  type(s), target :: z
  type(ref), target :: a
  type(node), target :: n1, n2

  allocate (q)
  a = x      ! { dg-warning "Pointers to dummy argument 'r' of 'link' become undefined" }
  a = q      ! { dg-warning "Pointers to dummy argument 'r' of 'link' become undefined" }
  a = z%c(2) ! { dg-warning "Pointers to dummy argument 'r' of 'link' become undefined" }
  a = z%c    ! { dg-warning "Pointers to dummy argument 'r' of 'link_array' become undefined" }
  n1 = n2    ! { dg-warning "Pointers to dummy argument 'r' of 'link_node' become undefined" }

  ! The right-hand side is no target, the dummy has the VALUE attribute, or
  ! it is a call, which passes X itself.
  a = y
  a = f ()
  y = a
  call link (a, x)
end program
