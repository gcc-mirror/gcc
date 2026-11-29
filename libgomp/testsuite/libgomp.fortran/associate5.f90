! { dg-do run }
!
! PR 129002

module m
  implicit none
  type t
    integer :: k
    real(8) :: r
  end type
contains
  subroutine upd (w, n, lr)
    integer, intent(in) :: n
    real, intent(inout) :: w(n)
    real, intent(in), optional :: lr
    integer :: l
    associate (eta => lr, m => n)
      !$omp target teams distribute parallel do
      do l = 1, m
        w(l) = w(l) - eta
      end do
    end associate
  end subroutine

  subroutine upd2 (w, lr)
    real :: w(8)
    real, intent(in) :: lr
    integer :: l
    associate (eta => lr)
      !$omp target
      do l = 1, 8
        w(l) = w(l) * eta
      end do
      !$omp end target
    end associate
  end subroutine
end module

program p
  use m
  implicit none
  real :: w(8), x, c(5), v(20), y(10)
  integer :: i, k
  type(t) :: d
  character(len=5) :: str
  integer :: a(5)
  complex(8) :: z, zw(8)
  logical :: flag

  w = 1.0
  call upd (w, 8, 0.5)
  if (any (w /= 0.5)) stop 1
  call upd2 (w, 4.0)
  if (any (w /= 2.0)) stop 2

  x = 3.0
  associate (s => x)
    associate (s2 => s)
      !$omp target teams distribute parallel do
      do i = 1, 8
        w(i) = s + s2
      end do
    end associate
  end associate
  if (any (w /= 6.0)) stop 3

  c = [1., 2., 3., 4., 5.]
  d = t(7, 2.5d0)
  associate (s => c(3), r => d%r, kk => d%k)
    !$omp target parallel do
    do i = 1, 8
      w(i) = s * i + real (r) + kk
    end do
  end associate
  do i = 1, 8
    if (w(i) /= 3.0 * i + 9.5) stop 4
  end do

  str = 'abcde'
  z = (1d0, -2d0)
  flag = .true.
  associate (ch => str, zz => z, f => flag)
    !$omp target teams distribute parallel do
    do i = 1, 5
      a(i) = ichar (ch(i:i))
      if (f) zw(i) = zz * i
    end do
  end associate
  do i = 1, 5
    if (a(i) /= ichar (str(i:i))) stop 5
    if (zw(i) /= z * i) stop 6
  end do

  ! A scalar associate name is firstprivate in a target region.
  k = 1
  associate (s => k)
    !$omp target
      s = 2
    !$omp end target
  end associate
  if (k /= 1) stop 7

  ! A non-scalar one is mapped tofrom.
  y = [(real (i), i = 1, 10)]
  associate (vv => y(2:5))
    !$omp target teams distribute parallel do
    do i = 1, 4
      vv(i) = -vv(i)
    end do
  end associate
  if (any (y(2:5) /= [-2., -3., -4., -5.])) stop 8

  ! Shared on the host when associated outside the construct.
  v = 0
  associate (s => v(2))
    !$omp parallel num_threads(4)
      !$omp single
        s = 5
      !$omp end single
    !$omp end parallel
  end associate
  if (v(2) /= 5) stop 9
end program
