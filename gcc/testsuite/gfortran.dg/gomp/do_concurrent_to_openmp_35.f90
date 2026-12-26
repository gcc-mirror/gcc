! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 129843

subroutine warned (a, c, n)
  implicit none
  integer, intent(in) :: n
  real(8), intent(inout) :: a(n), c(n)
  real(8) :: t
  integer :: i

  !$omp target data map(to: a) map(tofrom: c) ! { dg-warning "uses the host copy of 'a', which may differ" }
  do concurrent (i = 1:n) ! { dg-warning "runs on the host because only some iterations may define 't'" }
    ! { dg-warning "uses the host copy of 'a', which may differ" "" { target *-*-* } .-1 }
    if (a(i) > 5d0) t = a(i)
  end do
  !$omp end target data

  ! The mask, and the outer of two constructs.
  !$omp target data map(to: a) ! { dg-warning "uses the host copy of 'a', which may differ" }
  !$omp target data map(tofrom: c)
  do concurrent (i = 1:n, a(i) > 5d0) ! { dg-warning "runs on the host because only some iterations may define 't'" }
    ! { dg-warning "uses the host copy of 'a', which may differ" "" { target *-*-* } .-1 }
    t = 1d0
  end do
  !$omp end target data
  !$omp end target data

  !$omp target data map(tofrom: c) ! { dg-warning "uses the host copy of 'x', which may differ" }
  associate (x => c)
    do concurrent (i = 1:n) ! { dg-warning "uses the host copy of 'x', which may differ" }
      print *, x(i) ! { dg-warning "Input/output statement at .1. keeps DO CONCURRENT serial" }
    end do
  end associate
  !$omp end target data
end subroutine warned

subroutine not_warned (a, c, d, n)
  implicit none
  integer, intent(in) :: n
  real(8), intent(inout) :: a(n), c(n), d(n)
  real(8) :: t, s
  integer :: i, j

  !$omp target data map(to: a) map(tofrom: c, s, i, j)
  ! Offloaded.
  do concurrent (i = 1:n)
    c(i) = a(i)
  end do
  ! No mapped variable.
  do concurrent (i = 1:n)
    if (d(i) > 5d0) t = d(i)
  end do
  do concurrent (i = 1:n) local(s)
    s = d(i)
    if (s > 5d0) t = s
  end do
  do concurrent (i = 1:n)
    do concurrent (j = 1:n)
      if (d(j) > 5d0) t = d(j)
    end do
  end do
  !$omp end target data

  do concurrent (i = 1:n)
    if (a(i) > 5d0) t = a(i)
  end do
end subroutine not_warned
