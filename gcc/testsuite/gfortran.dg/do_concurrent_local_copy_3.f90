! { dg-do compile }
!
! PR 129038

subroutine s (x)
  implicit none
  type t
    integer :: a
  end type
  class(*) :: x
  integer :: i
  select type (y => x)
  class is (t)
    do concurrent (i = 1:2) local(y) ! { dg-error "polymorphic associate name" }
      y%a = i
    end do
    do concurrent (i = 1:2) local_init(y) ! { dg-error "polymorphic associate name" }
      y%a = i
    end do
  end select
end subroutine
