! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
! PR 128590

subroutine few_rows (a)
  real :: a(100000,3)
  integer :: i, j
  do concurrent (i = 1:100000, j = 1:3)
     a(i,j) = i + j
  end do
end subroutine few_rows

subroutine many_rows (a)
  real :: a(50,1000)
  integer :: i, j
  do concurrent (i = 1:50, j = 1:1000)
     a(i,j) = i + j
  end do
end subroutine many_rows

subroutine unknown_rows (a, n, m)
  integer :: n, m, i, j, k
  real :: a(n,m,m)
  do concurrent (i = 1:n, j = 1:m, k = 1:m)
     a(i,j,k) = i + j + k
  end do
end subroutine unknown_rows

! { dg-final { scan-tree-dump-times "#pragma omp target" 4 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd" 2 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd collapse\\(2\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd \[^\n\r\]*collapse\\(3\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp for nowait collapse\\(1\\)\[\n\r\]" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp for \[^\n\r\]*collapse\\(2\\)\[\n\r\]" 2 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel private\\(i\\.\[0-9\]+\\)" 2 "original" } }
! { dg-final { scan-tree-dump-times "ANNOTATE_EXPR <\[^\n\r\]*, ivdep>" 2 "original" } }
