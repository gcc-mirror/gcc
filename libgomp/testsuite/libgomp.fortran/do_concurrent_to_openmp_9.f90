! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

module m
  implicit none
contains
  subroutine small (a, n, x)
    integer, intent(in) :: n
    real, intent(inout) :: a(:)
    real, intent(in), optional :: x(:)
    integer :: i
    do concurrent (i = 1:n)
      a(i) = a(i) + 100
      if (present (x)) a(i) = a(i) + x(i)
    end do
  end subroutine
end module

program p
  use m
  implicit none
  type t
    real :: v(4)
  end type
  real :: a(1000), c(1000)
  real, allocatable :: d(:)
  type(t) :: s
  integer :: i

  a = 0
  c = 0
  !$omp target data map(tofrom: a)
    do concurrent (i = 1:1000)
      a(i) = i
    end do
    ! a is present on the device, so these small constructs run there.
    do concurrent (i = 1:3)
      a(i) = a(i) + 100
    end do
    call small (a, 2)
  !$omp end target data
  if (any (a(1:2) /= [201., 202.]) .or. a(3) /= 103. .or. a(4) /= 4.) stop 1

  ! Not present: on the host.
  do concurrent (i = 1:3)
    c(i) = c(i) + i
  end do
  call small (c, 3)
  call small (c, 2, [1., 1.])
  if (any (c(1:3) /= [202., 203., 103.]) .or. c(4) /= 0.) stop 2

  allocate (d(10))
  d = 1
  s%v = 2
  !$omp target data map(tofrom: d, s)
    do concurrent (i = 1:10)
      d(i) = 5
    end do
    do concurrent (i = 1:2)
      d(i) = d(i) + s%v(i)
    end do
    !$omp target
      s%v(3) = 9
    !$omp end target
    do concurrent (i = 3:3)
      d(i) = d(i) + s%v(i)
    end do
  !$omp end target data
  if (any (d(1:3) /= [7., 7., 14.]) .or. d(4) /= 5.) stop 3

  do concurrent (i = 1:0)
    c(i) = -1
  end do
  do concurrent (i = 5:5)
    c(i) = -5
  end do
  if (c(5) /= -5. .or. any (c(6:) /= 0.)) stop 4
end program
