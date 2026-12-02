! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
! PR 128590
!
! DO CONCURRENT constructs that -fdo-concurrent-to-openmp=device lowers to
! a host 'parallel do simd' instead.  Conditional lastprivate, which a
! variable defined by some iterations needs, is not allowed on DISTRIBUTE;
! a called procedure would have to be available on the device; an
! assumed-size array cannot be mapped implicitly, nor a pointer without
! attaching it; and in a PURE procedure, which may itself be compiled for
! the device, a nested target construct would not run its body.  A
! definition after a GOTO or after an EXIT from a BLOCK construct may be
! skipped, so it is conditional too.

module m
  implicit none
contains
  pure real function f (x)
    real, intent(in) :: x
    f = x + 1.0
  end function f

  pure subroutine in_pure (a, n)
    integer, intent(in) :: n
    real, intent(inout) :: a(n)
    integer :: i
    do concurrent (i = 1:n)
       a(i) = a(i) * 2.0
    end do
  end subroutine in_pure
end module m

subroutine conditional_def (a, n, key, idx)
  integer :: n, i, idx
  real :: a(n), key
  do concurrent (i = 1:n)
     if (a(i) == key) idx = i
  end do
end subroutine conditional_def

subroutine calls_proc (a, b, n)
  use m
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     b(i) = f (a(i))
  end do
end subroutine calls_proc

subroutine assumed_size (a, n)
  integer :: n, i
  real :: a(*)
  do concurrent (i = 1:n)
     a(i) = 0.0
  end do
end subroutine assumed_size

subroutine pointer_array (p, n)
  integer :: n, i
  real, pointer :: p(:)
  do concurrent (i = 1:n)
     p(i) = 0.0
  end do
end subroutine pointer_array

subroutine skipped_by_goto (a, n, x)
  integer :: n, i, x
  real :: a(n)
  do concurrent (i = 1:n)
     a(i) = 0.0
     if (i /= 5) goto 10
     x = 3
10   continue
  end do
end subroutine skipped_by_goto

subroutine skipped_by_exit (a, n, x)
  integer :: n, i, x
  real :: a(n)
  do concurrent (i = 1:n)
     a(i) = 0.0
     blk: block
       if (i /= 7) exit blk
       x = 7
     end block blk
  end do
end subroutine skipped_by_exit

! { dg-final { scan-tree-dump-not "#pragma omp target" "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 7 "original" } }
