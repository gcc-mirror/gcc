! { dg-do run }
! PR fortran/82173
! Module variables of a PDT with a LEN parameter that has no LEN-dependent
! array or string component each take their own LEN value.
module m
  implicit none
  type :: v(n)
    integer, len :: n
    integer :: j = 31
  end type
  type(v(2)) :: r
  type(v(5)) :: s
end module

program p
  use m
  implicit none
  if (r%n /= 2) stop 1
  if (s%n /= 5) stop 2
  if (r%j /= 31 .or. s%j /= 31) stop 3
end program
