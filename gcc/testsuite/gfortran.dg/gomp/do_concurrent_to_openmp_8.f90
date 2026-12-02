! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
! PR 128590
!
! An offloaded DO CONCURRENT may call a declare target procedure, which
! is available on the device; one that calls any other procedure runs on
! the host.  A declare target procedure may call the others, so each also
! has a version for the device.

module m
  implicit none
contains
  pure real function on_device (x)
    !$omp declare target
    real, intent(in) :: x
    on_device = 2.0 * x
  end function on_device

  pure subroutine split (x, hi, lo)
    !$omp declare target
    real, intent(in) :: x
    real, intent(out) :: hi, lo
    hi = aint (x)
    lo = x - hi
  end subroutine split

  pure real function host_only (x)
    real, intent(in) :: x
    host_only = x + 1.0
  end function host_only
end module m

subroutine calls_declare_target (a, b, c, n)
  use m
  integer :: n, i
  real :: a(n), b(n), c(n), h, l
  do concurrent (i = 1:n)
     call split (on_device (a(i)), h, l)
     b(i) = h
     c(i) = l
  end do
end subroutine calls_declare_target

subroutine calls_host_only (a, b, n)
  use m
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     b(i) = on_device (host_only (a(i)))
  end do
end subroutine calls_host_only

! { dg-final { scan-tree-dump-times "#pragma omp target" 1 "original" } }
! { dg-final { scan-tree-dump-times "if \\(OMP_TARGET_DEVICE_MATCHES <0, host\\)> != 0\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 3 "original" } }
