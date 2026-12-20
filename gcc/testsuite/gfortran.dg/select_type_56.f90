! { dg-do run }
! { dg-options "-O2" }
!
! PR 128761

module m
  implicit none
  type s
    integer :: i = 0
  end type
  type, extends(s) :: s2
    integer :: m = 0
  end type
  type t
    class(s), allocatable :: x
  end type
contains
  integer function pick (flag)
    logical, intent(in) :: flag
    type(t), target :: t1, t2
    type(t), pointer :: p
    allocate (t1%x, source=s2(1, 11))
    allocate (t2%x, source=s2(2, 22))
    if (flag) then
      p => t1
    else
      p => t2
    end if
    pick = -1
    select type (y => p%x)
    class is (s2)
      pick = y%m
    end select
  end function
end module

program p
  use m
  implicit none
  if (pick (.true.) /= 11) stop 1
  if (pick (.false.) /= 22) stop 2
end program
