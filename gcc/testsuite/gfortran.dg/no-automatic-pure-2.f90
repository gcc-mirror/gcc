! { dg-do compile }
! { dg-options "-fno-automatic" }
!
! PR 129373

pure integer function f1 (n)
  integer, intent(in) :: n
  integer, save :: i = 0 ! { dg-error "SAVE attribute at .1. cannot be specified in a PURE procedure" }
  f1 = n + i
end function

pure integer function f2 (n)
  integer, intent(in) :: n
  integer :: i ! { dg-error "SAVE attribute at .1. cannot be specified in a PURE procedure" }
  save
  i = n
  f2 = i
end function
