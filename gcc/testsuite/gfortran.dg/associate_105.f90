! { dg-do run }
!
! PR 125012
!
module m
  implicit none
  type t
    integer :: re = 1, len = 2, kind = 3
    character(4) :: c(2) = ['wxyz', 'WXYZ']
    integer :: v(3) = [7, 8, 9]
  end type
  type other
    real :: re, v
    integer :: c
  end type
contains
  subroutine names
    associate (x => ft (6), y => fa (3))
      if (x%re /= 6 .or. x%len /= 2 .or. x%kind /= 3) stop 1
      if (x%c(2) /= 'WXYZ' .or. x%c(1)(2:3) /= 'xy') stop 2
      associate (v => x%v, c => x%c, e => y(3))
        if (v(2) /= 8 .or. any (v(1:2) /= [7, 8])) stop 3
        if (c(1)(1:2) /= 'wx' .or. any (c(1:2) /= ['wxyz', 'WXYZ'])) stop 4
        if (e%re /= 3 .or. any (e%v /= [10, 11, 12])) stop 5
      end associate
      if (any (y%re /= [1, 2, 3]) .or. y(2)%v(3) /= 11) stop 6
    end associate
  end subroutine
  subroutine inquiries
    associate (s => fs (5), a => fsa (4), z => fz (3), n => fi (3))
      if (s%len /= 5 .or. s(2:3) /= 'bc' .or. s(:2) // s(4:) /= 'abde') stop 7
      if (a%len /= 4 .or. a(2) /= 'bbbb' .or. a(1)(2:3) /= 'aa') stop 8
      if (any (a(1:2) /= ['aaaa', 'bbbb'])) stop 9
      if (z%kind /= 8 .or. kind (z%re) /= 8) stop 10
      if (any (z(2:3)%im /= [4d0, 6d0]) .or. z(1)%re /= 1d0) stop 11
      if (n%kind /= 8 .or. kind (n) /= 8 .or. n /= 9) stop 12
    end associate
  end subroutine
  function ft (i) result (r)
    integer, intent(in) :: i
    type(t) :: r
    r%re = i
  end function
  function fa (n) result (r)
    integer, intent(in) :: n
    type(t) :: r(n)
    integer :: i
    do i = 1, n
      r(i)%re = i
      r(i)%v = r(i)%v + i
    end do
  end function
  function fs (n) result (r)
    integer, intent(in) :: n
    character(len=n) :: r
    r = 'abcdefgh'
  end function
  function fsa (n) result (r)
    integer, intent(in) :: n
    character(len=n) :: r(2)
    r(1) = repeat ('a', n)
    r(2) = repeat ('b', n)
  end function
  function fz (n) result (r)
    integer, intent(in) :: n
    complex(8) :: r(n)
    integer :: i
    r = [(cmplx (i, 2*i, 8), i = 1, n)]
  end function
  integer(8) function fi (i)
    integer, intent(in) :: i
    fi = i*i
  end function
end module

program p
  use m
  call names
  call inquiries
end program
