! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 129843

! Offloaded.
subroutine all_blocks (a, c, n)
  implicit none
  integer, intent(in) :: n
  real(8), intent(in) :: a(n)
  real(8), intent(inout) :: c(n)
  real(8) :: t
  integer :: i
  do concurrent (i = 1:n)
    if (a(i) > 0d0) then
      t = a(i)
    else if (a(i) < -1d0) then
      t = -a(i)
    else
      t = 1d0
    end if
    c(i) = 2d0 * t
  end do
  do concurrent (i = 1:n)
    if (a(i) > 0d0) then
      if (a(i) > 1d0) then
        t = a(i)
      else
        t = 1d0
      end if
    else
      block
        t = -a(i)
      end block
    end if
    c(i) = 2d0 * t
  end do
  do concurrent (i = 1:n)
    select case (mod (i, 4))
    case default
      t = a(i)
    case (0)
      t = 1d0
    case (1:2)
      t = 2d0
    end select
    c(i) = 2d0 * t
  end do
end subroutine all_blocks

! On the host.
subroutine cycle_in_block (a, c, n)
  implicit none
  integer, intent(in) :: n
  real(8), intent(in) :: a(n)
  real(8), intent(inout) :: c(n)
  real(8) :: t
  integer :: i
  do concurrent (i = 1:n) ! { dg-warning "runs on the host because only some iterations may define 't'" }
    if (a(i) > 0d0) then
      if (a(i) > 1d0) cycle
      t = a(i)
    else
      t = 1d0
    end if
    c(i) = 2d0 * t
  end do
end subroutine cycle_in_block

! Serial.
subroutine some_blocks (a, c, n)
  implicit none
  integer, intent(in) :: n
  real(8), intent(in) :: a(n)
  real(8), intent(inout) :: c(n)
  real(8) :: t
  integer :: i
  do concurrent (i = 1:n) ! { dg-warning "references 't' before every iteration defines it" }
    if (a(i) > 0d0) then
      t = a(i)
    else if (a(i) <= 0d0) then
      t = -a(i)
    end if
    c(i) = 2d0 * t
  end do
  do concurrent (i = 1:n) ! { dg-warning "references 't' before every iteration defines it" }
    if (a(i) > 0d0) then
      t = a(i)
    else
      if (a(i) < -1d0) t = -a(i)
    end if
    c(i) = 2d0 * t
  end do
  do concurrent (i = 1:n) ! { dg-warning "references 't' before every iteration defines it" }
    select case (mod (i, 2))
    case (0)
      t = a(i)
    case (1)
      t = 1d0
    end select
    c(i) = 2d0 * t
  end do
  do concurrent (i = 1:n) ! { dg-warning "references 't' before every iteration defines it" }
    outer: if (a(i) > 0d0) then
      if (a(i) > 1d0) exit outer
      t = a(i)
    else
      t = 1d0
    end if outer
    c(i) = 2d0 * t
  end do
end subroutine some_blocks

! { dg-final { scan-tree-dump-times "#pragma omp target" 3 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 4 "original" } }
