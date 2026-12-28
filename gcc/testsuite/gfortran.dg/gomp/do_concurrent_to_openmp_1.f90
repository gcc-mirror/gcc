! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! -fdo-concurrent-to-openmp=host lowers DO CONCURRENT to an OpenMP
! 'parallel do simd' that collapses one loop per concurrent-control, the
! last one outermost as in the serial lowering.

subroutine one_control (a, b, n)
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     b(i) = a(i) * a(i)
  end do
end subroutine one_control

subroutine two_controls (c, m)
  integer :: m, i, j
  real :: c(m,m)
  do concurrent (i = 1:m, j = 1:m)
     c(i,j) = real(i) + real(j)
  end do
end subroutine two_controls

subroutine strided (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = n:1:-3)
     a(i) = 0.0
  end do
end subroutine strided

subroutine with_cycle (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = 1:n)
     if (a(i) < 0.0) cycle
     a(i) = sqrt (a(i))
  end do
end subroutine with_cycle

subroutine type_spec (a, n)
  integer :: n
  real :: a(n)
  do concurrent (integer(8) :: k = 1:n)
     a(k) = 1.0
  end do
end subroutine type_spec

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 5 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp for" 5 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd" 5 "original" } }
! { dg-final { scan-tree-dump-times "collapse\\(2\\)" 2 "original" } }
! { dg-final { scan-tree-dump "for \\(count\[^\n\]*\n *for \\(count\[^\n\]*\n\[^\n\]*\n *j\\.\[0-9\]+ = \[^\n\]*\n *i\\.\[0-9\]+ = " "original" } }
