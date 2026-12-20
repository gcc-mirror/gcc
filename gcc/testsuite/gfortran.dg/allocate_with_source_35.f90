! { dg-do run }
!
! PR 128761

program p
  implicit none
  type t
    integer :: i
  end type
  class(t), allocatable :: x(:), z(:,:)
  integer :: k
  allocate (x(9), source=[(t(k), k = 1, 9)])
  allocate (z, source=reshape (x, [3, 3]))
  if (rank (z) /= 2 .or. any (shape (z) /= [3, 3])) stop 1
  if (any (reshape (z%i, [9]) /= [(k, k = 1, 9)])) stop 2
  deallocate (z)
  allocate (z, source=spread (x(1:3), 1, 2))
  if (rank (z) /= 2 .or. any (shape (z) /= [2, 3])) stop 3
  if (z(2,3)%i /= 3 .or. z(1,1)%i /= 1) stop 4
end
