! { dg-do compile }
!
! PR 129038

subroutine s (n, r)
  implicit none
  integer, intent(in) :: n
  integer :: i, r(2)
  integer :: x(n)
  !$omp allocate(x) align(64)
  x = 1
  do concurrent (i = 1:2) local_init(x) shared(r)
    x(i) = 5
    r(i) = sum (x)
  end do
end subroutine
