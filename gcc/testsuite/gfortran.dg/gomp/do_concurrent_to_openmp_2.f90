! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! DO CONCURRENT constructs that keep the serial lowering: parallel
! execution would reorder I/O, an OpenMP directive in the body or around
! the construct would be nested illegally or oversubscribe the threads,
! and a construct nested in a lowered one would put a parallel region
! inside a simd region.  TARGET DATA does not block the lowering.  A
! branch from outside into the construct, a legacy extension, could not
! enter an OpenMP construct.

subroutine has_io (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = 1:n)
     write (*,*) a(i)
  end do
end subroutine has_io

subroutine directive_in_body (a, n)
  integer :: n, i
  real :: a(n)
  do concurrent (i = 1:n)
     !$omp atomic
     a(i) = a(i) + 1.0
  end do
end subroutine directive_in_body

subroutine inside_parallel (a, n)
  integer :: n, i
  real :: a(n)
  !$omp parallel
  do concurrent (i = 1:n)
     a(i) = 0.0
  end do
  !$omp end parallel
end subroutine inside_parallel

subroutine inside_target (a, n)
  integer :: n, i
  real :: a(n)
  !$omp target
  do concurrent (i = 1:n)
     a(i) = 0.0
  end do
  !$omp end target
end subroutine inside_target

subroutine nested (a, n)
  integer :: n, i, j
  real :: a(n,n)
  do concurrent (i = 1:n)
     do concurrent (j = 1:n)
        a(i,j) = real(i) * real(j)
     end do
  end do
end subroutine nested

subroutine inside_target_data (a, n)
  integer :: n, i
  real :: a(n)
  !$omp target data map(tofrom: a)
  do concurrent (i = 1:n)
     a(i) = 1.0
  end do
  !$omp end target data
end subroutine inside_target_data

subroutine branch_into (a, n)
  integer :: n, i
  real :: a(n)
  if (n > 2) goto 10 ! { dg-warning "Label at .1. is not in the same block" }
  do concurrent (i = 1:n)
     a(i) = 2.0
10 end do ! { dg-warning "Label at .1. is not in the same block" }
! { dg-warning "ignoring loop annotation" "" { target *-*-* } .-1 }
end subroutine branch_into

! One 'parallel' each from inside_parallel, nested and inside_target_data.
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 3 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd" 2 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp atomic" 1 "original" } }
