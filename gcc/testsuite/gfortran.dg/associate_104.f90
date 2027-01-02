! { dg-do run }
!
! PR 125012
!
program p
  implicit none
  associate (a => f (3))
    associate (d => g (a), z => '1234')
      if (d%v /= 3) stop 1
      block
        integer(len (z)) :: i
        if (kind (i) /= 4) stop 2
      end block
    end associate
  end associate
contains
  function f (i) result (r)
    integer, intent(in) :: i
    type t
      sequence
      integer :: v
    end type
    type(t) :: r
    r%v = i
  end function
  function g (x) result (r)
    type t
      sequence
      integer :: v
    end type
    type(t), intent(in) :: x
    type(t) :: r
    r%v = x%v
  end function
end program
