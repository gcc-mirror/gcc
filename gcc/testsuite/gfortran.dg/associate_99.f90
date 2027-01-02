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
    associate (a => f (1, 2))      ! { dg-error "More actual than formal" }
    end associate
    associate (a => nosuch (1))    ! { dg-error "has no IMPLICIT type" }
      print *, a%i
    end associate
    associate (a => f (1))
      print *, a%j                 ! { dg-error "is not a member of" }
      a%i = 2                      ! { dg-error "variable definition context" }
    end associate
    associate (a => f (1))
      associate (b => a + 1)       ! { dg-error "binary numeric operator|binary intrinsic numeric operator" }
        print *, b%i
      end associate
    end associate
    select type (a => g (1, 2))    ! { dg-error "More actual than formal" }
    type is (t)
    end select
    select type (a => f (1))       ! { dg-error "shall be polymorphic" }
    type is (t)
    end select
    select type (a => g (1))
      print *, a%i                 ! { dg-error "Expected TYPE IS" }
    type is (t)
      print *, a%j                 ! { dg-error "is not a member of" }
    end select
  end subroutine
  function f (k) result (r)
    integer, intent(in) :: k
    type(t) :: r
    r%i = k
  end function
  function g (k) result (r)
    integer, intent(in) :: k
    class(t), allocatable :: r
    allocate (r, source=t(k))
  end function
end module
