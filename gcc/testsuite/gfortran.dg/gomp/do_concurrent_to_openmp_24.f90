! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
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
end module

! { dg-final { scan-tree-dump-times "#pragma omp target" 1 "original" } }
