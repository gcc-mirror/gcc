! { dg-do run }
!
! PR 129004

module m
contains
  function f (a) result (r)
    real(8), intent(in) :: a(:)
    real(8), allocatable :: r(:)
    integer :: i
    allocate (r, mold=a)
    !$omp target teams distribute parallel do
    do i = 1, size (a)
      r(i) = -a(i)
    end do
  end function

  function g (a)
    real(8), intent(in) :: a(:)
    real(8), allocatable :: g(:)
    integer :: i
    allocate (g(size (a)))
    !$omp target
    do i = 1, size (a)
      g(i) = 2 * a(i)
    end do
    !$omp end target
  end function
end module

program p
  use m
  real(8) :: a(5) = [1, 2, 3, 4, 5]
  if (any (f (a) /= -a)) stop 1
  if (any (g (a) /= 2 * a)) stop 2
end program
