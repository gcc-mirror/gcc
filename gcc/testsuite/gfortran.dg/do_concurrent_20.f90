! { dg-do run }
!
! PR 129038

module m
  implicit none
  type t
    integer a, b
  end type
contains
  subroutine auto(n, m, r)
    integer n, m, r(3), i
    integer x(0:n, 2:m)
    x = -1
    n = n + 5
    do concurrent (i=1:3) local(x)
      x = i
      r(i) = sum (x) + 100*size (x) + 1000*lbound (x, 2)
    end do
    if (any (x /= -1)) stop 1
    do concurrent (i=1:3) local_init(x)
      x(0, 2) = i
      r(i) = r(i) + 10000*sum (x)
    end do
    if (any (x /= -1)) stop 2
  end subroutine

  subroutine adjustable(n, a, r)
    integer n, a(n), r(3), i
    do concurrent (i=1:3) local_init(a)
      a(1) = a(1) + i
      r(i) = sum (a)
    end do
    if (any (a /= [1, 2])) stop 3
  end subroutine

  subroutine chars(n, r)
    integer n, i
    character(len=1) r(3)
    character(len=n) c(n)
    c = repeat ('a', n)
    do concurrent (i=1:3) local_init(c)
      c(1)(1:1) = achar (iachar ('0') + i)
      if (c(2) /= repeat ('a', n)) error stop 4
      r(i) = c(1)(1:1)
    end do
    if (any (c /= repeat ('a', n))) stop 5
  end subroutine

  subroutine cyc(n, r)
    integer n, r(4), i
    type(t) x(n)
    r = 0
    do concurrent (i=1:4) local(x)
      x = t(i, -i)
      if (mod (i, 2) == 0) cycle
      r(i) = sum (x%a)
    end do
  end subroutine

  function f(n, r)
    integer, intent(in) :: n
    integer, intent(out) :: r(3)
    integer f(n), g(n)
    integer i
    f = 7
    do concurrent (i=1:3) local_init(f)
      f(1) = f(1) + i
      r(i) = sum (f)
    end do
    return
  entry g(n, r)
    g = 4
    do concurrent (i=1:3) local(g)
      g = i
      r(i) = sum (g)
    end do
  end function

  function h(n, r) result(y)
    integer, intent(in) :: n
    integer, intent(out) :: r(3)
    integer y(n)
    integer i
    do concurrent (i=1:3) local(y)
      y = i
      r(i) = sum (y)
    end do
    y = 5
  end function

  function hi(n, r) result(y)
    integer, intent(in) :: n
    integer, intent(out) :: r(3)
    integer y(n)
    integer i
    y = 6
    do concurrent (i=1:3) local_init(y)
      y(1) = y(1) + i
      r(i) = sum (y)
    end do
  end function
end module

program p
  use m
  implicit none
  integer r(4), a(2), n
  character(len=1) s(3)
  n = 2
  call auto (n, 4, r)
  if (n /= 7) stop 6
  if (any (r(1:3) /= [-67091, -57082, -47073])) stop 7
  a = [1, 2]
  call adjustable (2, a, r)
  if (any (r(1:3) /= [4, 5, 6])) stop 8
  call chars (3, s)
  if (any (s /= ['1','2','3'])) stop 9
  call cyc (3, r)
  if (any (r /= [3, 0, 9, 0])) stop 10
  if (any (f(2, r) /= 7)) stop 11
  if (any (r(1:3) /= [15, 16, 17])) stop 12
  if (any (g(3, r) /= 4)) stop 13
  if (any (r(1:3) /= [3, 6, 9])) stop 14
  if (any (h(2, r) /= 5)) stop 15
  if (any (r(1:3) /= [2, 4, 6])) stop 16
  if (any (hi(2, r) /= 6)) stop 17
  if (any (r(1:3) /= [13, 14, 15])) stop 18
end program
