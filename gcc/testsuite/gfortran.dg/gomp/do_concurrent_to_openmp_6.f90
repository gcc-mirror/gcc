! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
! PR 128590
!
! -fdo-concurrent-to-openmp=device lowers DO CONCURRENT to 'target teams
! distribute parallel do simd'; with several concurrent-controls, it
! chooses at run time between that and 'target teams distribute parallel
! do' around a sequential IVDEP loop for the first control.  Scalars that
! the body defines in place are mapped tofrom, since a target construct
! otherwise makes them firstprivate.  The DO variable of a loop in a
! BLOCK construct is defined by every iteration, so plain lastprivate
! gives it its value.

subroutine offloaded (a, b, n)
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     b(i) = sqrt (a(i))
  end do
end subroutine offloaded

subroutine collapsed (c, m)
  integer :: m, i, j
  real, allocatable :: c(:,:)
  do concurrent (i = 1:m, j = 1:m)
     c(i,j) = real(i) * real(j)
  end do
end subroutine collapsed

subroutine with_locality (a, n, s, flag)
  integer :: n, i, t
  real :: a(n), s
  logical :: flag
  do concurrent (i = 1:n) reduce(+:s) shared(flag) local(t)
     t = 2 * i
     s = s + a(i) * real(t)
     if (a(i) < 0.0) flag = .true.
  end do
end subroutine with_locality

subroutine temp_lastprivate (a, b, n)
  integer :: n, i
  real :: a(n), b(n), t
  do concurrent (i = 1:n)
     t = a(i) + 1.0
     b(i) = t * t
  end do
end subroutine temp_lastprivate

subroutine char_part (s, n)
  integer :: n, i
  character(len=100) :: s
  do concurrent (i = 1:n)
     s(i:i) = 'x'
  end do
end subroutine char_part

subroutine in_target_data (a, n)
  integer :: n, i, k
  real :: a(n)
  !$omp target data map(tofrom: a)
  do k = 1, 10
     do concurrent (i = 1:n)
        a(i) = a(i) + 1.0
     end do
  end do
  !$omp end target data
end subroutine in_target_data

subroutine do_in_block (a, b, n)
  integer :: n, i, jb
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     block
       do jb = 1, 3
          b(i) = b(i) + a(i) * jb
       end do
     end block
  end do
end subroutine do_in_block

subroutine read_only (a, x, y, str)
  real :: a(:)
  real, intent(in) :: x(:), y
  character(len=*), intent(in) :: str
  integer :: i
  do concurrent (i = 1:size (a)) shared(x, y)
     if (str(1:1) == 'a') a(i) = x(i) + y
  end do
end subroutine read_only

! { dg-final { scan-tree-dump-times "#pragma omp target" 10 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target data" 1 "original" } }
! { dg-final { scan-tree-dump-not "OMP_TARGET_DEVICE_MATCHES" "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp teams" 9 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp distribute" 9 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd" 8 "original" } }
! { dg-final { scan-tree-dump-times "collapse\\(2\\)" 3 "original" } }
! { dg-final { scan-tree-dump "#pragma omp parallel private\\(i\\.\[0-9\]+\\)" "original" } }
! { dg-final { scan-tree-dump-times "ANNOTATE_EXPR <\[^\n\r\]*, ivdep>" 1 "original" } }
! { dg-final { scan-tree-dump "target map\\(tofrom:\\*flag\\)" "original" } }
! { dg-final { scan-tree-dump "map\\(tofrom:\\*s\\) map\\(alloc:s \\\[pointer assign, bias: 0\\\]\\) if\\(\[^\n\r\]*\\)\n" "original" } }
! { dg-final { scan-tree-dump "target map\\(to:\\*a\\) map\\(alloc:a \\\[pointer assign, bias: 0\\\]\\) map\\(tofrom:t\\)" "original" } }
! { dg-final { scan-tree-dump "target map\\(to:\[^\n\r\]*x\\.0\[^\n\r\]* map\\(to:\\*y\\) map\\(alloc:y \\\[pointer assign, bias: 0\\\]\\) map\\(to:\\*str\\)" "original" } }
! { dg-final { scan-tree-dump "distribute lastprivate\\(t\\)" "original" } }
! { dg-final { scan-tree-dump "distribute lastprivate\\(jb\\)" "original" } }
