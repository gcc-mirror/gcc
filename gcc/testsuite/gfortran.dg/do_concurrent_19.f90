! { dg-do run }
!
! PR 129038

module m
  implicit none
contains
  subroutine auto(n, a)
    integer, intent(in) :: n
    character(len=1), intent(out) :: a(3)
    character(len=n) x
    integer i
    x = 'abc'
    do concurrent (i=1:3) local(x)
      x = repeat (achar (iachar ('0') + i), n)
      a(i) = x(1:1)
    end do
    if (x /= 'abc') stop 1
    do concurrent (i=1:3) local_init(x)
      x(2:2) = achar (iachar ('0') + i)
      a(i) = x(2:2)
      if (x(1:1) /= 'a' .or. x(3:3) /= 'c') error stop 2
    end do
    if (x /= 'abc') stop 3
  end subroutine

  subroutine assumed(x, a)
    character(len=*), intent(inout) :: x
    character(len=1), intent(out) :: a(3)
    integer i
    do concurrent (i=1:3) local_init(x)
      x(1:1) = achar (iachar ('0') + i)
      a(i) = x(1:1)
      if (x(2:) /= 'bc') error stop 4
    end do
    if (x /= 'abc') stop 5
  end subroutine

  function c(s)
    character(len=1), intent(out) :: s(:)
    character(len=3) c, d
    integer i
    c = 'abc'
    do concurrent (i=1:size(s)) local_init(c)
      c(2:2) = achar (iachar ('0') + i)
      s(i) = c(2:2)
      if (c(1:1) /= 'a' .or. c(3:3) /= 'c') error stop 6
    end do
    return
  entry d(s)
    d = 'xyz'
    do concurrent (i=1:size(s)) local(d)
      d = 'q' // achar (iachar ('0') + i) // 'q'
      s(i) = d(2:2)
    end do
  end function

  function v(n, s)
    integer, intent(in) :: n
    character(len=1), intent(out) :: s(:)
    character(len=n) v
    integer i
    do concurrent (i=1:size(s)) local(v)
      v = repeat (achar (iachar ('0') + i), n)
      s(i) = v(n:n)
    end do
    v = 'abc'
  end function

  function w(n, s)
    integer, intent(in) :: n
    character(len=1), intent(out) :: s(:)
    character(len=n) w
    integer i
    do concurrent (i=1:size(s)) local_init(w)
      w = repeat (achar (iachar ('0') + i), n)
      s(i) = w(1:1)
    end do
    w = 'xyz'
  end function
end module

program p
  use m
  implicit none
  character(len=1) a(3)
  character(len=3) :: y = 'abc'
  character(len=:), pointer :: q
  character(len=4), target :: t1 = 'abcd', t2 = 'wxyz'
  integer i
  call auto (3, a)
  if (any (a /= ['1','2','3'])) stop 7
  call assumed (y, a)
  if (any (a /= ['1','2','3'])) stop 8
  if (c(a) /= 'abc') stop 9
  if (any (a /= ['1','2','3'])) stop 10
  if (d(a) /= 'xyz') stop 11
  if (any (a /= ['1','2','3'])) stop 12
  q => t1
  do concurrent (i=1:3) local_init(q)
    a(i) = q(i:i)
    q => t2
  end do
  if (.not. associated (q, t1)) stop 13
  if (any (a /= ['a','b','c'])) stop 14
  if (v(3, a) /= 'abc') stop 15
  if (any (a /= ['1','2','3'])) stop 16
  if (w(3, a) /= 'xyz') stop 17
  if (any (a /= ['1','2','3'])) stop 18
end program
