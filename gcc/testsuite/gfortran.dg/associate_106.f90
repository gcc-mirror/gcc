! { dg-do compile }
!
! PR 125012
!
module m
  implicit none
  type t
    integer :: i
  end type
contains
  subroutine s
    associate (n => fi (), x => fr (), a => ft ())
      print *, n%i	! { dg-error "nonderived-type variable" }
      print *, n%re	! { dg-error "must be applied to a COMPLEX" }
      print *, x%len	! { dg-error "must be applied to a CHARACTER" }
      print *, a%kind	! { dg-error "is not a member of the 't' structure" }
      print *, a%j	! { dg-error "is not a member of the 't' structure" }
    end associate
  end subroutine
  integer function fi ()
    fi = 1
  end function
  real function fr ()
    fr = 1.
  end function
  type(t) function ft ()
    ft%i = 1
  end function
end module
