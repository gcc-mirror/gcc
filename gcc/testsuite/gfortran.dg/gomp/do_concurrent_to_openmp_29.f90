! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  integer :: g(100), h(100), k(100)
  common /c/ k
  !$omp declare target (g)
  !$omp declare target link (h)
  !$omp declare target (/c/)
contains
  subroutine enter_var (n)
    integer :: n, i
    do concurrent (i = 1:n)
      g(i) = g(i) + i
    end do
  end subroutine

  subroutine read_enter_var (b, n)
    integer :: n, i, b(n)
    do concurrent (i = 1:n)
      b(i) = g(i)
    end do
  end subroutine

  subroutine common_var (n)
    integer :: n, i
    do concurrent (i = 1:n)
      k(i) = i
    end do
  end subroutine

  real function result_var (x)
    !$omp declare target
    real, intent(in) :: x(:)
    integer :: i
    result_var = 0
    do concurrent (i = 1:size (x)) reduce(+:result_var)
      result_var = result_var + x(i)
    end do
  end function

  subroutine link_var (n)
    integer :: n, i
    do concurrent (i = 1:n)
      h(i) = h(i) + i
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp target" 2 "original" } }
