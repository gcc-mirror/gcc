! { dg-do compile }
! { dg-require-effective-target fortran_large_real }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  integer, parameter :: wp = selected_real_kind (precision (0.0_8) + 1)
  type t
    integer :: i
    real(wp) :: r
  end type
contains
  subroutine wide_var (x, n)
    integer :: n, i
    real(wp) :: x(n)
    do concurrent (i = 1:n)
      x(i) = i ! { dg-warning "Type REAL\\(\[0-9\]+\\) at .1. is not supported on the device, so DO CONCURRENT runs on the host" }
    end do
  end subroutine

  subroutine wide_complex (z, n)
    integer :: n, i
    complex(wp) :: z(n)
    do concurrent (i = 1:n)
      z(i) = i ! { dg-warning "Type COMPLEX\\(\[0-9\]+\\)" }
    end do
  end subroutine

  subroutine wide_component (y, n)
    integer :: n, i
    type(t) :: y(n)
    do concurrent (i = 1:n)
      y(i)%i = i ! { dg-warning "Type REAL" }
    end do
  end subroutine

  subroutine wide_conversion (a, n)
    integer :: n, i
    real(8) :: a(n)
    do concurrent (i = 1:n)
      a(i) = real (real (i, wp) / 3, 8) ! { dg-warning "Type REAL" }
    end do
  end subroutine

  subroutine wide_reduce (s, b, n)
    integer :: n, i
    real(wp) :: s
    real(8) :: b(n)
    do concurrent (i = 1:n) reduce(+:s)
      s = s + b(i) ! { dg-warning "Type REAL" }
    end do
  end subroutine

  subroutine narrow_add (x, n)
    integer :: n, i
    integer(1) :: x
    do concurrent (i = 1:n) reduce(+:x) ! { dg-warning "Reduction of 'x' at .1. is not supported on the device for its kind and operation, so DO CONCURRENT runs on the host" }
      x = x + 1_1
    end do
  end subroutine

  subroutine narrow_ieor (x, y, n)
    integer :: n, i
    integer(2) :: x, y
    do concurrent (i = 1:n) reduce(max:x) reduce(ieor:y) ! { dg-warning "Reduction of 'y'" }
      x = max (x, int (i, 2))
      y = ieor (y, int (i, 2))
    end do
  end subroutine

  subroutine narrow_max (x, n)
    integer :: n, i
    integer(1) :: x
    do concurrent (i = 1:n) reduce(max:x)
      x = max (x, int (i, 1))
    end do
  end subroutine

  subroutine narrow_array (x, n)
    integer :: n, i
    integer(1) :: x(3)
    do concurrent (i = 1:n) reduce(+:x)
      x(1) = x(1) + 1_1
    end do
  end subroutine

  subroutine narrow_logical (l, n)
    integer :: n, i
    logical(1) :: l
    do concurrent (i = 1:n) reduce(.or.:l)
      l = l .or. i == 7
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp target" 3 "original" } }
