! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

program p
  implicit none
  integer, parameter :: n = 64, m = 500
  integer :: i, j, k(n,m), h(16), href(16)
  real(8) :: a(n,m), s(16), sref(16)

  href = 0
  sref = 0
  do j = 1, m
    do i = 1, n
      k(i,j) = 1 + mod (i / 3 + j, 16)
      a(i,j) = i + 0.5d0 * j
      href(k(i,j)) = href(k(i,j)) + 1
      sref(k(i,j)) = sref(k(i,j)) + a(i,j)
    end do
  end do

  ! Neighboring iterations of the first control update the same element.
  h = 0
  s = 0
  do concurrent (i = 1:n, j = 1:m) reduce(+:h, s)
    h(k(i,j)) = h(k(i,j)) + 1
    s(k(i,j)) = s(k(i,j)) + a(i,j)
  end do
  if (any (h /= href)) stop 1
  if (any (abs (s - sref) > 1d-6 * sref)) stop 2
end program
