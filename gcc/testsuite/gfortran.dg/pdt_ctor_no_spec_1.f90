! { dg-do run }
! A structure constructor of a PDT without a type-spec list, whose component
! values are not type parameters, takes the default type parameters.  The
! failed match for the type parameters must not leave the template replaced
! by an instance.
module m
  implicit none
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 2
    real(k) :: v(n)
    integer :: tag = 99
    logical :: flag = .true.
  end type
end module

program p
  use m
  implicit none
  type(t) :: b

  b = t(v=[3.0_4, 4.0_4], tag=5)
  if (b%k /= 4 .or. b%n /= 2) stop 1
  if (b%tag /= 5) stop 2
  if (.not. b%flag) stop 3
  if (abs (sum (b%v) - 7.0_4) > 1.0e-6_4) stop 4
end program
