! { dg-do run }
!
! PR 129371

program main
  implicit none
  integer, parameter :: n = 3000
  integer :: r(n), e(n), i, k

  e = [(k, k = 1, n)]

  r = 0
  !$omp parallel do
  do i = 1, n
    block
      integer :: w(mod (i, 10) + 1)
      w = 1
      r(i) = sum (w) - size (w) + i
    end block
  end do
  if (any (r /= e)) stop 1

  r = 0
  !$omp parallel do
  do i = 1, n
    block
      integer :: w(mod (i, 7) + 1, mod (i, 5) + 2)
      w = 1
      r(i) = sum (w) - size (w) + i
    end block
  end do
  if (any (r /= e)) stop 2

  r = 0
  !$omp parallel do
  do i = 1, n
    block
      character(len=mod (i, 4) + 1) :: c(mod (i, 6) + 1)
      c = 'abcdefgh'
      r(i) = i
      if (size (c) /= mod (i, 6) + 1 .or. len (c) /= mod (i, 4) + 1) r(i) = -1
      if (c(size (c)) /= 'abcdefgh'(1:len (c))) r(i) = -2
    end block
  end do
  if (any (r /= e)) stop 3

  r = 0
  !$omp parallel do
  do i = 1, n
    block
      integer :: a(mod (i, 5) + 1)
      a = 1
      block
        integer :: b(size (a) + mod (i, 3))
        b = 2
        r(i) = sum (a) + sum (b) - size (a) - 2 * size (b) + i
      end block
    end block
  end do
  if (any (r /= e)) stop 4

  r = 0
  !$omp parallel do
  do i = 1, n
    blk: block
      integer :: w(mod (i, 6) + 1)
      w = 1
      r(i) = i
      if (size (w) > 3) exit blk
      r(i) = r(i) + sum (w) - size (w)
    end block blk
  end do
  if (any (r /= e)) stop 5

  r = 0
  !$omp parallel
  !$omp single
  do i = 1, n
    !$omp task firstprivate(i)
    block
      integer :: w(mod (i, 6) + 1)
      w = 3
      r(i) = sum (w) - 3 * size (w) + i
    end block
    !$omp end task
  end do
  !$omp end single
  !$omp end parallel
  if (any (r /= e)) stop 6
end program
