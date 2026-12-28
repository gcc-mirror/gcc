! { dg-do run }
! { dg-additional-options "-fcheck=bounds" }
!
! PR 129374

program main
  implicit none
  integer, parameter :: n = 20
  integer :: a(n,n), b(n,n), c(n,2,n), d(n,2,n), m(n), i, j, k, nn

  ! Limits that need setup code.
  nn = n
  a = 0
  b = 0
  forall (i = 1:nn)
    forall (j = 1:min (i, 100)) a(j,i) = i + j
  end forall
  do i = 1, n
    b(1:i,i) = [(i + j, j = 1, i)]
  end do
  if (any (a /= b)) stop 1

  m = [(i, i = 1, n)]
  a = 0
  b = 0
  forall (i = 1:nn, i /= 3)
    forall (j = half (i):m(i):max (1, i / 4), mod (i + j, 2) == 0)
      a(j,i) = i + j
    end forall
  end forall
  do i = 1, n
    if (i == 3) cycle
    do j = half (i), i, max (1, i / 4)
      if (mod (i + j, 2) == 0) b(j,i) = i + j
    end do
  end do
  if (any (a /= b)) stop 2

  ! Three levels.
  c = 0
  d = 0
  forall (i = 1:nn)
    forall (j = 1:min (i, 2), i > 2)
      forall (k = m(i):m(j):-2, k /= 5) c(k,j,i) = i + k
    end forall
  end forall
  do i = 3, n
    do j = 1, 2
      do k = i, j, -2
        if (k /= 5) d(k,j,i) = i + k
      end do
    end do
  end do
  if (any (c /= d)) stop 3

  ! The body changes the stride or the end.
  a = 0
  forall (i = 1:nn) a(i,i) = 1
  forall (i = 1:nn)
    forall (j = 1:nn:a(i,i)) a(j,i) = 11
  end forall
  if (any (a /= 11)) stop 4

  a(1,:) = m
  b = 0
  forall (i = 1:nn)
    forall (j = 1:a(1,i), mod (j, 3) /= 0)
      a(j,i) = 1
      b(j,i) = i
    end forall
  end forall
  do i = 1, n
    do j = 1, n
      if (b(j,i) /= merge (i, 0, j <= i .and. mod (j, 3) /= 0)) stop 5
    end do
  end do
contains
  pure integer function half (i)
    integer, intent(in) :: i
    half = max (1, i / 2)
  end function
end program
