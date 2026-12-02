! { dg-do run { target offload_device } }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
! { dg-set-target-env-var OMP_TARGET_OFFLOAD "mandatory" }
! PR 128590
!
! With offloading mandatory, DO CONCURRENT constructs lowered to target
! regions must run on the device, and data must come back from it.
! Data that the body only reads must not be copied back: here it is
! constant actual arguments, which may be in read-only storage.

module consts
  implicit none
  type pair
     real :: u, v
  end type pair
contains
  subroutine use_consts (a, x, y, str, p, z, w)
    real, intent(inout) :: a(:)
    real, intent(in) :: x(:), y
    character(len=*), intent(in) :: str
    type(pair), intent(in) :: p
    real, intent(in), optional :: z
    real, intent(in), target :: w
    integer :: i
    do concurrent (i = 1:size (a)) shared(x, y)
       a(i) = a(i) * x(i) + y + p%u + w
       if (str(2:2) == 'b') a(i) = a(i) + 1.0
       if (present (z)) a(i) = a(i) + z
    end do
  end subroutine use_consts
end module consts

program main
  use consts
  implicit none
  integer, parameter :: n = 4096
  integer :: i, j, w(4)
  real :: a(n), b(n), s
  logical :: flag

  do concurrent (i = 1:n)
     a(i) = real(i)
  end do
  do j = 1, n
     if (a(j) /= real(j)) stop 1
  end do

  s = 0.0
  do concurrent (i = 1:n) reduce(+:s)
     s = s + 1.0
  end do
  if (s /= real(n)) stop 2

  flag = .false.
  do concurrent (i = 1:n) shared(flag)
     if (i == 1234) flag = .true.
  end do
  if (.not. flag) stop 3

  !$omp target data map(to: a) map(from: b)
  do concurrent (i = 1:n)
     b(i) = 2.0 * a(i)
  end do
  !$omp end target data
  do j = 1, n
     if (b(j) /= 2.0 * real(j)) stop 4
  end do

  ! Too few iterations to offload, but the LOCAL_INIT data is on the
  ! device.
  w = 0
  !$omp target data map(tofrom: w)
  !$omp target
  w = 5
  !$omp end target
  b = -1.0
  do concurrent (i = 1:10) local_init(w)
     b(i) = w(1) + i
  end do
  !$omp end target data
  if (any (b(1:10) /= [(5.0 + i, i = 1, 10)])) stop 7

  a = 1.0
  call use_consts (a, [(2.0, i = 1, n)], 1.0, 'abc', pair (0.5, 0.0), &
                   0.25, 0.125)
  if (any (a /= 4.875)) stop 5
  a = 1.0
  call use_consts (a, [(2.0, i = 1, n)], 1.0, 'abc', pair (0.5, 0.0), &
                   w=0.125)
  if (any (a /= 4.625)) stop 6
end program main
