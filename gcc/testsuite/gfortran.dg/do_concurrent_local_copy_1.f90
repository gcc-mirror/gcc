! { dg-do run }
!
! PR 129038

module m
  implicit none
contains
  ! The copy of an explicit-shape result is packed and sized from its
  ! bounds, also when the result is empty or the caller's target strided.
  pure function f (n) result (r)
    integer, intent(in) :: n
    integer :: r(n)
    integer :: i, j
    r = [(10 * j, j = 1, n)]
    do concurrent (i = 1:2) local(r)
      r = i
    end do
  end function
  subroutine g (x, n)
    integer, intent(out) :: x(:)
    integer, intent(in) :: n
    x = f (n)
  end subroutine
  ! A selector with a nonconstant substring.
  subroutine h (s, n)
    character(*), intent(inout) :: s
    integer, intent(in) :: n
    character(4) :: r(2)
    integer :: i
    associate (y => s(1:n))
      do concurrent (i = 1:2) local_init(y) shared(r)
        y(i:i) = '*'
        r(i) = y
      end do
    end associate
    if (any (r /= ['*bc ', 'a*c '])) stop 5
  end subroutine
end module

program main
  use m
  implicit none
  integer :: x, i, r(3), z(0), a(6), b(3)
  real :: v(3)
  type t
    integer :: a, b
  end type
  type(t) :: d(3)
  character(4) :: s, c(2)
  character(:), allocatable :: e
  class(*), allocatable :: p

  ! Associate names.
  x = 10
  associate (y => x)
    do concurrent (i = 1:3) local_init(y)
      y = y + i
      r(i) = y
    end do
  end associate
  if (any (r /= [11, 12, 13]) .or. x /= 10) stop 1
  v = 1
  associate (w => v)
    do concurrent (i = 1:3) local(w)
      w = i
      r(i) = int (w(1))
    end do
  end associate
  if (any (r /= [1, 2, 3]) .or. any (v /= 1)) stop 2

  z = f (-5)
  a = -1
  call g (a(1:6:2), 3)
  if (any (a /= [10, -1, 20, -1, 30, -1])) stop 3
  b = -1
  call g (b(3:1:-1), 3)
  if (any (b /= [30, 20, 10])) stop 4

  s = 'abcd'
  call h (s, 3)
  if (s /= 'abcd') stop 6

  ! A component of an array, whose elements are not adjacent.
  d = t (1, 2)
  associate (y => d%a)
    do concurrent (i = 1:3) local_init(y)
      y(i) = i
      r(i) = sum (y)
    end do
  end associate
  if (any (r /= [3, 4, 5]) .or. any (d%a /= 1) .or. any (d%b /= 2)) stop 7

  ! A deferred-length selector.
  e = 'abcd'
  associate (y => e)
    do concurrent (i = 1:2) local_init(y)
      y(i:i) = '*'
      c(i) = y
    end do
  end associate
  if (any (c /= ['*bcd', 'a*cd']) .or. e /= 'abcd') stop 8

  ! SELECT TYPE.
  allocate (p, source = 10)
  select type (y => p)
  type is (integer)
    do concurrent (i = 1:3) local_init(y)
      y = y + i
      r(i) = y
    end do
    if (y /= 10) stop 9
  end select
  if (any (r /= [11, 12, 13])) stop 10
  deallocate (e, p)
end program
