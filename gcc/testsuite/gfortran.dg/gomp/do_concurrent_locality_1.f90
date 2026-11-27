! { dg-do compile }
!
! PR 129038

subroutine s
  integer, save :: x, y, z
  !$omp declare target (x)
  !$omp declare target link (y)
  !$omp declare target local (z)
  integer :: i
  do concurrent (i = 1:3) local(x, y) local_init(z)
    x = i
    y = i
    z = i
  end do
contains
  subroutine t
    !$omp declare target
  end subroutine
end subroutine
