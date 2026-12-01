! { dg-do run }
! PR fortran/82173
! An explicit initializer of a variable of a type that has a PDT component
! with LEN-dependent storage takes effect for every component.
module m
  implicit none
  type :: u(n)
    integer, len :: n
    integer :: j = 31
    real :: a(n)
    character(len=n) :: s
  end type
  type :: w
    type(u(4)) :: cu
    integer :: q = 1
  end type
  type(w) :: mw = w(u(4)(j = 99, a = [1.,2.,3.,4.], s = 'abcd'), q = 6)
end module

program p
  use m
  implicit none
  if (mw%q /= 6) stop 1
  if (mw%cu%j /= 99) stop 2
  if (any (mw%cu%a /= [1.,2.,3.,4.])) stop 3
  if (mw%cu%s /= 'abcd') stop 4
end program
