! { dg-do run }
!
! PR 128761

module m
  implicit none
  type s
    integer, allocatable :: v(:)
  end type
  integer :: calls = 0
contains
  subroutine e6 (x)
    class(s), intent(in) :: x(6)
    calls = calls + 1
  end subroutine
  subroutine az (x)
    class(s), intent(in) :: x(*)
    calls = calls + 1
  end subroutine
  subroutine mk (a)
    class(s), allocatable, intent(out) :: a(:,:)
    integer :: n
    allocate (a(2,3))
    do n = 1, 6
      a(mod (n - 1, 2) + 1, (n - 1) / 2 + 1)%v = [n]
    end do
  end subroutine
end module

program p
  use m
  implicit none
  class(s), allocatable :: a(:,:), b(:,:), c(:,:)
  call mk (a)
  call e6 ((a))
  call mk (b)
  call az ((b))
  call mk (c)
  call e6 (c)
  call az (c)
  if (calls /= 4) stop 1
  if (c(2,3)%v(1) /= 6) stop 2
end program
