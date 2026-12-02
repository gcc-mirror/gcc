! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp -Wunused-variable -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  integer :: g(100)
  !$omp declare target local(g)
contains
  pure integer function host_only (k)
    !$omp declare target enter(host_only) device_type(host)
    integer, intent(in) :: k
    host_only = 2 * k
  end function

  pure integer function any_device (k)
    !$omp declare target enter(any_device)
    integer, intent(in) :: k
    any_device = 2 * k
  end function

  subroutine call_host_only (b, n)
    integer :: n, b(n), i
    do concurrent (i = 1:n)
      b(i) = host_only (i) ! { dg-warning "Reference to 'host_only' at .1. keeps DO CONCURRENT on the host" }
    end do
  end subroutine

  subroutine call_any_device (b, n)
    integer :: n, b(n), i
    do concurrent (i = 1:n)
      b(i) = any_device (i)
    end do
  end subroutine

  subroutine assumed_rank (x, b, n)
    integer :: x(..), n, b(n), i
    do concurrent (i = 1:n)
      b(i) = rank (x) ! { dg-warning "Variable 'x' at .1. cannot be mapped implicitly" }
    end do
  end subroutine

  subroutine equivalenced (b, n)
    integer :: n, b(n), i, e(100), f(100)
    equivalence (e, f)
    e = 1
    do concurrent (i = 1:n)
      b(i) = f(mod (i, 100) + 1) ! { dg-warning "Variable 'f' at .1. cannot be mapped implicitly" }
    end do
  end subroutine

  subroutine target_local (b, n)
    integer :: n, b(n), i
    do concurrent (i = 1:n)
      b(i) = g(mod (i, 100) + 1) ! { dg-warning "Variable 'g' at .1. cannot be mapped implicitly" }
    end do
  end subroutine

  pure subroutine block_parameter (c, n)
    integer, intent(in) :: n
    character(len=3), intent(out) :: c(n)
    integer :: i
    do concurrent (i = 1:n)
      block
        character(len=3), parameter :: names(3) = ['abc', 'def', 'ghi']
        integer :: unused ! { dg-warning "Unused variable 'unused'" }
        c(i) = names(mod (i, 3) + 1)
      end block
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp target" 2 "original" } }
