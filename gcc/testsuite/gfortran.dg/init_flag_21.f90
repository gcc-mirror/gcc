! { dg-do compile }
! { dg-additional-options "-finit-derived -Werror" }
!
! PR fortran/129351 - set locus for named constants c_null_ptr, c_null_funptr
!
! Contributed by Hans Pabst

module m
  use, intrinsic :: iso_c_binding, only: c_ptr ,   c_null_ptr, &
                                         c_funptr, c_null_funptr
  implicit none
contains
  function f() result(p)
    type(c_ptr) :: p
    p = c_null_ptr
  end function
  function g()
    type(c_funptr) :: g
    g = c_null_funptr
  end function
end module
