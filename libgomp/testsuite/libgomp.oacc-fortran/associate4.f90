! { dg-do run }
!
! PR 129002

module m
  implicit none
  type c
    real, allocatable :: block(:)
  end type
contains
  subroutine sr (a, r)
    integer :: a(..)
    integer :: r(4)
    integer :: i
    select rank (b => a)
    rank (0)
      !$acc parallel loop copyout(r)
      do i = 1, 4
        r(i) = b + i
      end do
    end select
  end subroutine

  subroutine comp (d)
    type(c) :: d
    integer :: i
    associate (mc => d)
      !$acc parallel loop copy(mc%block)
      do i = 1, size (mc%block)
        mc%block(i) = mc%block(i) + 1
      end do
    end associate
  end subroutine
end module

program p
  use m
  implicit none
  class(*), allocatable :: u
  type(c) :: d
  integer :: r(4), i, n
  complex(8) :: z, zr(4)

  u = 5
  select type (v => u)
  type is (integer)
    !$acc parallel loop copyout(r)
    do i = 1, 4
      r(i) = v + i
    end do
  end select
  if (any (r /= [6, 7, 8, 9])) stop 1

  n = 10
  call sr (n, r)
  if (any (r /= [11, 12, 13, 14])) stop 2

  z = (1d0, -2d0)
  associate (zz => z)
    !$acc parallel loop copyout(zr)
    do i = 1, 4
      zr(i) = zz * i
    end do
  end associate
  if (any (zr /= [(z * i, i = 1, 4)])) stop 3

  allocate (d%block(64))
  d%block = 1.0
  call comp (d)
  if (any (d%block /= 2.0)) stop 4
end program
