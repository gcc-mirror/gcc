! { dg-do run }
! { dg-additional-options "-fcheck=bounds" }
!
! PR 128761

module m
  implicit none
  type t(n)
    integer, len :: n
    integer :: a(n)
  end type
  type w
    type(t(2)) :: q
  end type
contains
  subroutine s (x)
    class(t(2)) :: x(2:3)
    if (x(2)%a(1) /= 11 .or. x(2)%a(2) /= 12) stop 1
    if (x(3)%a(1) /= 21 .or. x(3)%a(2) /= 22) stop 2
  end
  subroutine sz (x)
    class(t(2)) :: x(*)
    if (x(1)%a(1) /= 11 .or. x(2)%a(2) /= 22) stop 3
  end
  subroutine sw (x)
    class(w) :: x(2:3)
    if (x(2)%q%a(1) /= 11 .or. x(2)%q%a(2) /= 12) stop 4
    if (x(3)%q%a(1) /= 21 .or. x(3)%q%a(2) /= 22) stop 5
  end
  subroutine swz (x)
    class(w) :: x(*)
    if (x(1)%q%a(1) /= 11 .or. x(2)%q%a(2) /= 22) stop 6
  end
end

program p
  use m
  implicit none
  type(t(2)) :: y(2)
  type(w) :: v(2)
  y(1)%a = [11, 12]
  y(2)%a = [21, 22]
  call s (y)
  call sz (y)
  v%q = y
  call sw (v)
  call swz (v)
end
