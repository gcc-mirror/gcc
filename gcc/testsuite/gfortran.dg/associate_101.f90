! { dg-do compile }
!
! PR 126968
! PR 125012
!
module m
  type :: g_t
     integer :: v(3) = 9
  end type
  type :: r_t
     integer :: v = 5
  end type
end module

program p
  use m
  implicit none
  associate (q => fcn ())
    if (q%v(2) == 5) stop 1    ! { dg-error "Syntax error in IF-expression" }
  end associate
contains
  function fcn () result (y)
    type(r_t) :: y
  end function
end program
