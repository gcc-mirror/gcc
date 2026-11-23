! { dg-do compile }
!
! PR 128764

module m
  implicit none
  type :: t
    integer :: c
  end type
  type, extends(t) :: t2
    integer :: d
  end type
end module

subroutine s1
  use m
  implicit class(t) (x), type(t) (y), integer(8) (i)
  allocatable :: r, a(:), x, xa(:), y, i(:)
  allocate (real :: r, a(3))
  allocate (t2 :: x, xa(2))
  allocate (t :: y)
  allocate (integer(8) :: i(2))
end subroutine

subroutine s2
  allocatable :: a(:)
  call s3
contains
  subroutine s3
    allocate (real :: a(4))
  end subroutine
end subroutine

subroutine s4
  implicit real(8) (d)
  allocatable :: a(:), d(:)
  allocate (integer :: a(3))  ! { dg-error "is type incompatible" }
  allocate (real(4) :: d(2))  ! { dg-error "differs from the kind type parameter" }
end subroutine

subroutine s5
  implicit none
  allocatable :: z(:)  ! { dg-error "has no IMPLICIT type" }
  allocate (real :: z(2))
end subroutine
