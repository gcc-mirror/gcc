! { dg-do run }
!
! PR 129002

module m
  implicit none
  type t
    integer :: k
  end type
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
      !$omp target teams distribute parallel do map(from:r)
      do i = 1, 4
        r(i) = b + i
      end do
    rank (1)
      !$omp target teams distribute parallel do map(from:r)
      do i = 1, 4
        r(i) = b(i) * 2
      end do
      !$omp target
        b(2) = 0
      !$omp end target
    end select
  end subroutine

  subroutine comp (d)
    type(c) :: d
    integer :: i
    associate (mc => d)
      !$omp target map(tofrom:mc%block)
      do i = 1, size (mc%block)
        mc%block(i) = mc%block(i) + 1
      end do
      !$omp end target
    end associate
  end subroutine
end module

program p
  use m
  implicit none
  class(*), allocatable :: u, ua(:)
  class(t), allocatable :: w
  type(c) :: d
  integer :: r(4), i, n, v4(4)
  complex(8) :: zr(4)

  u = (1d0, 2d0)
  select type (v => u)
  type is (complex(8))
    !$omp target teams distribute parallel do map(from:zr)
    do i = 1, 4
      zr(i) = v * i
    end do
  end select
  if (any (zr /= [((1d0, 2d0) * i, i = 1, 4)])) stop 1

  u = 5
  select type (v => u)
  type is (integer)
    !$omp target teams distribute parallel do map(from:r)
    do i = 1, 4
      r(i) = v + i
    end do
  end select
  if (any (r /= [6, 7, 8, 9])) stop 2

  allocate (w, source=t(3))
  select type (x => w)
  type is (t)
    !$omp target map(from:r)
      r = x%k
      x%k = 4
    !$omp end target
    if (x%k /= 4) stop 3
  end select
  if (any (r /= 3)) stop 4

  ua = [1, 2, 3, 4]
  select type (va => ua)
  type is (integer)
    !$omp target teams distribute parallel do map(from:r)
    do i = 1, 4
      r(i) = va(i) + 10
    end do
    !$omp target
      va(3) = -3
    !$omp end target
  end select
  if (any (r /= [11, 12, 13, 14])) stop 5
  select type (ua)
  type is (integer)
    if (any (ua /= [1, 2, -3, 4])) stop 6
  end select

  n = 10
  call sr (n, r)
  if (any (r /= [11, 12, 13, 14])) stop 7
  v4 = [1, 2, 3, 4]
  call sr (v4, r)
  if (any (r /= [2, 4, 6, 8])) stop 8
  if (any (v4 /= [1, 0, 3, 4])) stop 9

  allocate (d%block(64))
  d%block = 1.0
  call comp (d)
  if (any (d%block /= 2.0)) stop 10
end program
