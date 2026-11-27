! { dg-do compile }
!
! PR 129038

subroutine s
  integer, save :: x, y
  !$acc declare create (x)
  !$acc declare device_resident (y)
  integer :: i
  do concurrent (i = 1:3) local(x) local_init(y)
    x = i
    y = i
  end do
contains
  subroutine t
    !$acc routine seq
  end subroutine
end subroutine
