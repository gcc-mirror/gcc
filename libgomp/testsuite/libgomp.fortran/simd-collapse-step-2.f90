! { dg-do run }
! { dg-set-target-env-var OMP_NUM_THREADS "4" }
!
! PR 129176

module m
  implicit none
  integer :: n = 50, st = -3, st2 = 2
  integer :: a(60,60)
contains
  subroutine check (which, three, odd)
    integer, intent(in) :: which
    logical, intent(in) :: three, odd
    integer :: ii, jj, expect
    do jj = 1, 60
       do ii = 1, 60
          expect = 0
          if (ii <= n .and. (.not. three .or. mod (n - ii, -st) == 0)) then
             if (odd) then
                if (jj <= 7 .and. mod (jj - 1, st2) == 0) expect = 1
             else if (jj <= 3) then
                expect = 1
             end if
          end if
          if (a(ii,jj) /= expect) stop which
       end do
    end do
  end subroutine check

  subroutine in_parallel (i)
    integer, allocatable :: i
    integer :: j
    a = 0
    !$omp parallel
    !$omp do simd collapse(2)
    do i = n, 1, st
       do j = 1, 3
          a(i,j) = a(i,j) + 1
       end do
    end do
    !$omp end parallel
    call check (1, .true., .false.)
    if (i /= 1 + mod (n - 1, -st) + st .or. j /= 4) stop 11
  end subroutine in_parallel
end module m

program main
  use m
  implicit none
  integer, allocatable :: i, j
  integer :: k

  allocate (i, j)
  call in_parallel (i)

  a = 0
  !$omp parallel do simd collapse(2)
  do i = n, 1, st
     do k = 1, 3
        a(i,k) = a(i,k) + 1
     end do
  end do
  call check (2, .true., .false.)
  if (i /= 1 + mod (n - 1, -st) + st .or. k /= 4) stop 12

  a = 0
  !$omp parallel do simd collapse(2)
  do i = 1, n
     do j = 1, 7, st2
        a(i,j) = a(i,j) + 1
     end do
  end do
  call check (3, .false., .true.)
  if (i /= n + 1 .or. j /= 9) stop 13

  a = 0
  !$omp simd collapse(2)
  do i = n, 1, st
     do j = 1, 3
        a(i,j) = a(i,j) + 1
     end do
  end do
  call check (4, .true., .false.)
  if (i /= 1 + mod (n - 1, -st) + st .or. j /= 4) stop 14

  a = 0
  !$omp parallel
  !$omp do simd collapse(3)
  do i = n, 1, st
     do j = 1, 7, st2
        do k = 1, 1
           a(i,j) = a(i,j) + 1
        end do
     end do
  end do
  !$omp end parallel
  call check (5, .true., .true.)
  if (i /= 1 + mod (n - 1, -st) + st .or. j /= 9 .or. k /= 2) stop 15
end program main
