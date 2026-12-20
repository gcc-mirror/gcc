! { dg-do run }
!
! PR 128761

module m
  implicit none
  type s
    integer, allocatable :: v(:)
  end type
  type, extends(s) :: s2
    integer :: k = 0
  end type
contains
  subroutine take (x)
    class(s), intent(in) :: x(:)
    if (size (x) /= 3) stop 1
    if (x(3)%v(2) /= 30) stop 2
  end subroutine
  subroutine take_r (x)
    class(s), intent(in) :: x(..)
    if (size (x) /= 3) stop 3
  end subroutine
  subroutine take_u (x)
    class(*), intent(in) :: x(:)
    if (size (x) /= 3) stop 4
  end subroutine
  subroutine fill (a2)
    class(s2), allocatable, intent(out) :: a2(:)
    integer :: i
    allocate (a2(3))
    do i = 1, 3
      a2(i)%v = [i, 10*i]
    end do
  end subroutine
end module

program main
  use m
  implicit none
  ! The cleanup of each result also frees the components of its source,
  ! so each source is used once.
  class(s2), allocatable :: a(:), b(:), c(:), d(:), e(:)
  call fill (a)
  call fill (b)
  call fill (c)
  call fill (d)
  call fill (e)
  call take (reshape (a, [3]))
  call take (pack (b, [.true., .true., .true.]))
  call take (cshift (c, 0))
  call take_r (reshape (d, [3]))
  call take_u (reshape (e, [3]))
end program
