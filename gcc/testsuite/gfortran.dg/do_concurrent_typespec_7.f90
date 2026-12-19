! { dg-do compile }
!
! PR fortran/129583 - typespec in FORALL header shall not suppress type checks

program p
  implicit none
  do concurrent (integer :: i = 1.1:5:2) ! { dg-error "start expression" }
  end do
  do concurrent (integer :: i = 1:5.5:2) ! { dg-error "end expression" }
  end do
  do concurrent (integer :: i = 1:5:2.2) ! { dg-error "stride expression" }
  end do
  do concurrent (integer :: i = z'1':5:1) ! { dg-error "start expression" }
  end do
  do concurrent (integer :: i = 1:z'5':1) ! { dg-error "end expression" }
  end do
  do concurrent (integer :: i = 1:5:z'1') ! { dg-error "stride expression" }
  end do
end
