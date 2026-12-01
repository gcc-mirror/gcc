! { dg-do run }
! { dg-options "-fno-automatic" }
! PR fortran/82173
! A PDT local whose LEN parameter is a dummy argument is set up on each
! entry to the procedure, not at program start.
module m11
  implicit none
  type :: u(n)
    integer, len :: n
    integer :: j = 31
    real :: a(n)
  end type
contains
  subroutine s(n)
    integer :: n
    type(u(n)) :: x
    x%j = n
    if (x%n /= n .or. size (x%a) /= n .or. x%j /= n) stop 1
  end subroutine
end module

program p
  use m11
  call s(2)
  call s(3)
end program
