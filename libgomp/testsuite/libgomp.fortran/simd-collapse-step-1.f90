! { dg-do run }
! { dg-set-target-env-var OMP_NUM_THREADS "4" }
!
! PR 128791

program main
  implicit none
  integer :: i, j, k, n, st, st2
  integer :: a(60,60,8)

  n = 50
  st = -3
  st2 = 2

  a = 0
  !$omp parallel do simd collapse(2)
  do i = n, 1, st
     do j = 1, 3
        a(i,j,1) = a(i,j,1) + 1
     end do
  end do
  call check (1)

  a = 0
  !$omp parallel
  !$omp do simd collapse(3)
  do i = n, 1, st
     do j = 1, 7, st2
        do k = 1, 1
           a(i,j,1) = a(i,j,1) + 1
        end do
     end do
  end do
  !$omp end parallel
  call check (2)

  a = 0
  !$omp target teams distribute parallel do simd collapse(2) map(tofrom: a)
  do i = n, 1, st
     do j = 1, 3
        a(i,j,1) = a(i,j,1) + 1
     end do
  end do
  call check (3)

  a = 0
  call dummy_dovars (i, j)
  if (i /= n + 1 .or. j /= 4) stop 14
  call check (4)

  a = 0
  call dummy_dovars_step (i, j)
  if (i /= 1 + mod (n - 1, -st) + st .or. j /= 4) stop 15
  call check (5)

contains

  subroutine dummy_dovars (i, j)
    integer :: i, j
    !$omp parallel do simd collapse(2) default(none) shared(a, n)
    do i = 1, n
       do j = 1, 3
          a(i,j,1) = a(i,j,1) + 1
       end do
    end do
  end subroutine dummy_dovars

  subroutine dummy_dovars_step (i, j)
    integer :: i, j
    !$omp parallel do simd collapse(2)
    do i = n, 1, st
       do j = 1, 3
          a(i,j,1) = a(i,j,1) + 1
       end do
    end do
  end subroutine dummy_dovars_step

  subroutine check (which)
    integer, intent(in) :: which
    integer :: ii, jj, expect
    do jj = 1, 60
       do ii = 1, 60
          expect = 0
          if (which == 4) then
             if (ii <= n .and. jj <= 3) expect = 1
          else if (ii <= n .and. mod (n - ii, -st) == 0) then
             if (which == 2) then
                if (jj <= 7 .and. mod (jj - 1, st2) == 0) expect = 1
             else if (jj <= 3) then
                expect = 1
             end if
          end if
          if (a(ii,jj,1) /= expect) stop which
       end do
    end do
  end subroutine check
end program main
