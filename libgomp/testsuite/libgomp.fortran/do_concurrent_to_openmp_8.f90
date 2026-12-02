! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

module scale_m
  implicit none
contains
  pure subroutine scale_row (a, n, f)
    !$omp declare target
    integer, intent(in) :: n
    real, intent(inout) :: a(n)
    real, intent(in) :: f
    integer :: i
    do concurrent (i = 1:n)
      block
        real :: t
        t = a(i)
        associate (s => f * t)
          a(i) = s
        end associate
      end block
    end do
  end subroutine scale_row
end module scale_m

program p
  use scale_m
  implicit none
  integer, parameter :: n = 64, m = 32
  real :: a(n, m), b(n)
  integer :: i, j

  b = [(real (i), i = 1, n)]
  call scale_row (b, n, 3.0)
  if (any (b /= [(3.0 * i, i = 1, n)])) stop 1

  a = reshape ([(real (i), i = 1, n * m)], [n, m])
  do concurrent (j = 1:m)
    call scale_row (a(:, j), n, 2.0)
  end do
  do j = 1, m
    do i = 1, n
      if (a(i, j) /= 2.0 * (i + n * (j - 1))) stop 2
    end do
  end do
end program p
