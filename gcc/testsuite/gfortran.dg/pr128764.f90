! { dg-do compile }
!
! PR 128764

module m
  implicit none
  type :: t
    integer :: c
  end type
end module

module n
  use m
  implicit class(t) (x)
  allocatable :: xm
end module

program p
  use m
  implicit class(t) (x)
  allocatable :: x, xa(:)
  pointer :: xp
  type(t), target :: y
  x = t(1)
  xa = [t(1), t(2)]
  xp => y
  call s
contains
  subroutine s
    x = t(2)
  end subroutine
end program
