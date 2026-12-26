! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 129843

program p
  implicit none
  integer, parameter :: n = 1000
  real(8) :: a(n), c(n), t
  integer :: i

  a = 1d0
  c = 0d0
  !$omp target data map(to: a) map(tofrom: c)
  do concurrent (i = 1:n)
    if (a(i) > 0d0) then
      t = a(i)
    else
      t = -a(i)
    end if
    c(i) = 2d0 * t
  end do
  !$omp end target data
  if (any (c /= 2d0)) stop 1

  !$omp target data map(to: a) map(tofrom: c)
  do concurrent (i = 1:n)
    select case (mod (i, 3))
    case (0)
      t = a(i)
    case (1)
      t = 2d0 * a(i)
    case default
      t = 3d0 * a(i)
    end select
    c(i) = c(i) + t
  end do
  !$omp end target data
  if (any (c /= [(3d0 + mod (i, 3), i = 1, n)])) stop 2
end program p
