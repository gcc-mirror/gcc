! { dg-do run }
! { dg-options "-fno-automatic -ffrontend-optimize" }
!
! PR 129038

module m
  implicit none
contains
  integer function t (n)
    integer, intent(in) :: n
    character(:), allocatable :: s
    s = repeat ('ab', n)
    ! The right-hand side goes through a temporary.
    s = s(n:)
    if (s(1:1) /= 'b') stop 1
    t = len (s)
  end function
  subroutine dirty ()
    integer, volatile :: z(4000)
    z = 1234567
  end subroutine
end module

program main
  use m
  implicit none
  integer :: i
  do i = 1, 3
    call dirty ()
    if (t (2) /= 3) stop 2
  end do
end program
