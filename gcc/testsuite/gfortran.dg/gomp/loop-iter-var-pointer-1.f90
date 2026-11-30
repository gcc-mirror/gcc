! { dg-do compile }
!
! PR 129176

subroutine s (a, n, st)
  implicit none
  integer, pointer :: i, j
  integer, allocatable :: k
  integer :: n, st, m, a(60,60)

  !$omp parallel do
  do i = 1, n		! { dg-warning "iteration variable 'i' at .1. has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp parallel
  !$omp do
  do i = n, 1, st	! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do
  !$omp end parallel

  !$omp simd
  do i = 1, n		! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp parallel do simd collapse(2)
  do i = n, 1, st	! { dg-warning "has the POINTER attribute" }
     do j = 1, 3	! { dg-warning "iteration variable 'j' at .1. has the POINTER attribute" }
        a(i,j) = 1
     end do
  end do

  !$omp parallel do private(i)
  do i = 1, n		! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp taskloop
  do i = 1, n		! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp teams distribute
  do i = 1, n		! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp loop bind(thread)
  do i = 1, n		! { dg-warning "has the POINTER attribute" }
     a(i,1) = 1
  end do

  !$omp parallel do
  do m = 1, n
     do j = 1, 3	! { dg-warning "DO iteration variable 'j' at .1. has the POINTER attribute, but the association status of its private copy in the enclosing OpenMP construct is undefined" }
        a(m,j) = 1
     end do
  end do

  !$omp parallel
  do i = 1, n		! { dg-warning "DO iteration variable 'i' at .1. has the POINTER attribute" }
     a(i,1) = 1
  end do
  !$omp end parallel

  !$omp parallel shared(i)
  do i = 1, n
     a(i,1) = 1
  end do
  !$omp end parallel

  !$omp tile sizes(4)
  do i = 1, n
     a(i,1) = 1
  end do

  !$omp unroll partial(2)
  do i = 1, n
     a(i,1) = 1
  end do

  !$omp parallel do
  !$omp tile sizes(4)
  do i = 1, n
     a(i,1) = 1
  end do

  !$omp parallel do simd collapse(2)
  do k = n, 1, st
     do m = 1, 3
        a(k,m) = 1
     end do
  end do
end subroutine s
