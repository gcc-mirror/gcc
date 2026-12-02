! { dg-do compile { target { lp64 && { ! lp64 } } } }
!
! PR 128590

pure integer function ext (k)
  integer, intent(in) :: k
  ext = k
end function
