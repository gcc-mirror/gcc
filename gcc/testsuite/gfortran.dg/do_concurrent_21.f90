! { dg-do run }
! { dg-additional-options "-fdump-tree-original" }
!
! PR 129038

module other
  implicit none
  integer :: u = 7
end module

module m
  use other
  implicit none
  integer :: x = 5
  character(len=4) :: c = 'abcd'
  integer, target :: t1 = 1, t2 = 2
  integer, pointer :: q => t1
  interface
    module subroutine s(a)
      integer, intent(out) :: a(3)
    end subroutine
    module subroutine s2(a)
      integer, intent(out) :: a(3)
    end subroutine
  end interface
end module

submodule (m) sm
  implicit none
  integer :: z = 9
contains
  module procedure s
    integer i
    do concurrent (i=1:3) local(x, u)
      x = 10 * i
      u = x + 1
      a(i) = u
    end do
    do concurrent (i=1:3) local_init(c, q)
      c(i:i) = 'z'
      if (c(4:4) /= 'd') error stop 1
      if (q /= 1) error stop 2
      q => t2
    end do
  end procedure
end submodule

submodule (m:sm) sm2
  implicit none
contains
  module procedure s2
    integer i
    do concurrent (i=1:3) local_init(z, x)
      z = z + i
      x = x + i
      a(i) = z + x
    end do
  end procedure
end submodule

module bc
  use iso_c_binding, only: c_int, c_double
  implicit none
  integer(c_int), bind(c) :: v = 5
  real(c_double), bind(c, name='w_c') :: w = 2d0
contains
  integer(c_int) function f(a) bind(c)
    integer(c_int), intent(out) :: a(3)
    integer i
    f = 7
    do concurrent (i=1:3) local(f, v)
      f = 10 * i
      v = f + 1
      a(i) = v
    end do
  end function

  integer(c_int) function g(a) bind(c, name='g_c')
    integer(c_int), intent(out) :: a(3)
    integer i
    g = 8
    do concurrent (i=1:3) local_init(g, w)
      g = g + i
      w = w + i
      a(i) = g + nint (w)
    end do
  end function

  subroutine sd(a)
    integer, intent(out) :: a(3)
    integer kd, i
    data kd /3/
    do concurrent (i=1:3) local_init(kd)
      kd = kd + i
      a(i) = kd
    end do
    if (kd /= 3) error stop 9
  end subroutine
end module

module wk
  implicit none
  integer :: wv = 6
  !GCC$ ATTRIBUTES WEAK :: wv
contains
  subroutine sw(a)
    integer, intent(out) :: a(3)
    integer i
    do concurrent (i=1:3) local_init(wv)
      wv = wv + i
      a(i) = wv
    end do
    if (wv /= 6) error stop 10
  end subroutine
end module

program p
  use m
  use bc
  use wk, only: sw
  implicit none
  integer a(3)
  call s(a)
  if (x /= 5 .or. u /= 7) stop 3
  if (any (a /= [11, 21, 31])) stop 4
  if (c /= 'abcd') stop 5
  if (.not. associated (q, t1)) stop 6
  call s2(a)
  if (x /= 5) stop 7
  if (any (a /= [16, 18, 20])) stop 8
  if (f(a) /= 7 .or. v /= 5) stop 11
  if (any (a /= [11, 21, 31])) stop 12
  if (g(a) /= 8 .or. w /= 2d0) stop 13
  if (any (a /= [12, 14, 16])) stop 14
  call sd(a)
  if (any (a /= [4, 5, 6])) stop 15
  call sw(a)
  if (any (a /= [7, 8, 9])) stop 16
end program

! { dg-final { scan-tree-dump-not "static integer\\(kind=4\\) kd;" "original" } }
