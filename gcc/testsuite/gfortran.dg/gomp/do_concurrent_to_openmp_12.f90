! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
contains
  subroutine f (a, b, n)
    integer, intent(in) :: n
    real, intent(in) :: a(:)
    real, intent(inout) :: b(:)
    integer :: i
    do concurrent (i = 1:n)
      b(i) = b(i) + a(i)
    end do
  end subroutine

  subroutine g (c)
    real :: c(1000)
    integer :: i
    do concurrent (i = 1:1000)
      c(i) = 1.0
    end do
  end subroutine

  pure real function h (x)
    !$omp declare target
    real, intent(in) :: x
    h = 2 * x
  end function

  subroutine k (c, n)
    integer, intent(in) :: n
    real :: c(n)
    integer :: i
    do concurrent (i = 1:n)
      c(i) = h (c(i))
    end do
  end subroutine
end module

subroutine p (c, n)
  integer, intent(in) :: n
  real :: c(n)
  integer :: i
  do concurrent (i = 1:3)
    c(i) = 0.0
  end do
end subroutine

! In f, a is only referenced, so it is mapped 'to'; the construct runs on
! the host unless it has 32 iterations or a or b is present on the device.
! h is a declare target procedure, which may call the others, so each
! also has a version for the device, where the construct runs in place,
! in one thread unless it has two iterations.
! { dg-final { scan-tree-dump-times "#pragma omp target map\\(to:\\*\\(?a\\.0" 1 "original" } }
! { dg-final { scan-tree-dump-times "omp_target_is_present \\(dc_addr\\.\[0-9\]+, -5\\)" 3 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target \[^\n\r\]*if\\(D\\.\[0-9\]+\\)\n" 2 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel default\\(shared\\) if\\(D\\.\[0-9\]+\\)" 4 "original" } }
! { dg-final { scan-tree-dump-times "if \\(OMP_TARGET_DEVICE_MATCHES <0, host\\)> != 0\\)" 4 "original" } }
! g has 1000 iterations and k calls a procedure: no if clause.
! { dg-final { scan-tree-dump-times "#pragma omp target" 4 "original" } }
