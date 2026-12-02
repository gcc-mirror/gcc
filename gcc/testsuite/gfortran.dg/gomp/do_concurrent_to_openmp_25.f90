! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=device -fcheck=bounds" }
!
! PR 128590

subroutine s (a, b)
  real :: a(:), b(:)
  integer :: i
  do concurrent (i = 1:size (b))
    b(i) = a(i)
  end do
end subroutine
