! { dg-do compile }
! { dg-options "-fcray-pointer" }
!
! PR 101602

program p
  implicit none
  integer :: s(4), t(4), i
  pointer (pt, t)
  pt = loc (s)
  do concurrent (i = 1:4) local(t) ! { dg-error "Cray pointee not permitted for 't' in LOCAL locality-spec" }
    t = i
  end do
  do concurrent (i = 1:4) local_init(t) ! { dg-error "Cray pointee not permitted for 't' in LOCAL_INIT locality-spec" }
    t(i) = t(i) + 1
  end do
end program
