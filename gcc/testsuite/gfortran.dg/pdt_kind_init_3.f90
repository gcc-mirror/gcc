! { dg-do run }
! PR fortran/82173
! A component declared with one kind parameter keeps that kind when its
! initializer is an array constructor with a type-spec of another kind.
program p
  implicit none
  type :: t(k1, k2)
    integer, kind :: k1 = 4
    integer, kind :: k2 = 8
    integer(k1) :: x = 1, y(2) = [integer(k2) :: 7, 8]
    real(k2) :: r = 2.0_8
  end type
  type(t(4, 8)) :: v
  if (kind (v%x) /= 4) stop 1
  if (kind (v%y) /= 4) stop 2
  if (kind (v%r) /= 8) stop 3
  if (any (v%y /= [7, 8])) stop 4
end program
