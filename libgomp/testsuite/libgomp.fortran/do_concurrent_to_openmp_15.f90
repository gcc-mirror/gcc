! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
! PR 128590

program main
  implicit none
  call check (37, 3)
  call check (37, 300)
  call check (3, 50000)
contains
  subroutine check (n1, nrows)
    integer, intent(in) :: n1, nrows
    real(8), allocatable :: a(:,:), b(:,:)
    real(8) :: s, sref
    integer :: i, j, cnt, cref, t

    allocate (a(n1,nrows), b(n1,nrows))
    a = 0; b = 0
    s = 0; cnt = 0
    do concurrent (i = n1:1:-2, j = 1:nrows, mod (i + j, 3) /= 0) &
        reduce(+:s, cnt)
      a(i,j) = i + 100 * j
      s = s + a(i,j)
      cnt = cnt + 1
    end do
    sref = 0; cref = 0
    do j = 1, nrows
      do i = n1, 1, -2
        if (mod (i + j, 3) /= 0) then
          b(i,j) = i + 100 * j
          sref = sref + b(i,j)
          cref = cref + 1
        end if
      end do
    end do
    if (any (a /= b) .or. s /= sref .or. cnt /= cref) stop 1

    a = 0
    do concurrent (i = 1:n1, j = 1:nrows) local(t)
      t = i * j
      if (mod (t, 4) == 0) cycle
      a(i,j) = t
    end do
    do j = 1, nrows
      do i = 1, n1
        if (a(i,j) /= merge (0, i * j, mod (i * j, 4) == 0)) stop 2
      end do
    end do

    a = 0
    do concurrent (i = 2:2, j = 1:nrows)
      a(i,j) = j
    end do
    if (sum (a(2,:)) /= nrows * (nrows + 1d0) / 2 .or. any (a(1,:) /= 0)) &
      stop 3
  end subroutine check
end program main
