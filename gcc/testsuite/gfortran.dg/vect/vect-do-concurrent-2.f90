! { dg-do compile }
! { dg-require-effective-target vect_float }
!
! PR 129374

subroutine variable_end (a, b, c, n)
  integer :: n, i
  real :: a(n), b(n), c(n)
  do concurrent (i = 1:n)
    a(i) = b(i)*3. + c(i)*2. + b(i)*c(i) + b(i)*b(i)*c(i) &
	   + c(i)*c(i)*b(i) + 1.5*c(i)*c(i) - b(i)*b(i)*b(i)
  end do
end subroutine

subroutine constant_limits (a, b, c)
  integer :: i
  real :: a(1024), b(1024), c(1024)
  do concurrent (i = 1:1024)
    a(i) = b(i)*3. + c(i)*2. + b(i)*c(i) + b(i)*b(i)*c(i) &
	   + c(i)*c(i)*b(i) + 1.5*c(i)*c(i) - b(i)*b(i)*b(i)
  end do
end subroutine

subroutine variable_start (a, b, c, m, n)
  integer(4) :: m, n, i
  real :: a(n), b(n), c(n)
  do concurrent (i = m:n)
    a(i) = b(i)*3. + c(i)*2. + b(i)*c(i) + b(i)*b(i)*c(i) &
	   + c(i)*c(i)*b(i) + 1.5*c(i)*c(i) - b(i)*b(i)*b(i)
  end do
end subroutine

subroutine variable_start_8 (a, b, c, m, n)
  integer(8) :: m, n, i
  real :: a(n), b(n), c(n)
  do concurrent (i = m:n)
    a(i) = b(i)*3. + c(i)*2. + b(i)*c(i) + b(i)*b(i)*c(i) &
	   + c(i)*c(i)*b(i) + 1.5*c(i)*c(i) - b(i)*b(i)*b(i)
  end do
end subroutine

! { dg-final { scan-tree-dump-times "vectorized 1 loops" 4 "vect" } }
