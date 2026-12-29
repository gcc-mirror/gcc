! { dg-do compile }
!
! PR 130006

module m
  implicit none
  type p(k,l)
    integer, kind :: k = 4
    integer, len :: l = 3
    real(k) :: w(l)
  end type
contains
  pure integer function g(i)
    integer, intent(in) :: i
    g = i
  end function
  integer function h(i)
    integer, intent(in) :: i
    h = i
  end function
  type(p(8,g(1,2))) function f1(x) result(r) ! { dg-error "More actual than formal" }
    real, intent(in) :: x
    r%w = x
  end function
  type(p(8,g(1,2))) function f2(x) ! { dg-error "More actual than formal" }
    real, intent(in) :: x
    f2%w = x
  end function
  pure type(p(8,h(1))) function f3(x) result(r) ! { dg-error "impure function" }
    real, intent(in) :: x
    r%w = x
  end function
  class(p(8,g(1,2))) function f4(x) result(r) ! { dg-error "More actual than formal" }
    real, intent(in) :: x
    pointer :: r
    allocate (p(8,1) :: r)
  end function
  type(p(8,g(2))) function f5(x) result(r)
    real, intent(in) :: x
    r%w = x
  end function
end module
