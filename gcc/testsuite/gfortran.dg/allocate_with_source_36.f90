! { dg-do run }
!
! PR 128761

module m
  implicit none
  type s
    integer :: i = 0
  end type
  type, extends(s) :: s2
    integer :: j = 0
  end type
contains
  function fs2 (n) result (r)
    integer :: n, k
    class(s), allocatable :: r(:)
    allocate (r(n), source=[(s2(k, 10*k), k = 1, n)])
  end
end

program p
  use m
  implicit none
  class(s), allocatable :: x(:), z1(:), z2(:,:)
  integer :: k
  allocate (z1, source=fs2 (3))
  select type (z1)
  type is (s2)
    if (any (z1%i /= [1, 2, 3]) .or. any (z1%j /= [10, 20, 30])) stop 1
  class default
    stop 2
  end select
  allocate (x(4), source=[(s2(k, 10*k), k = 1, 4)])
  allocate (z2, source=reshape (x, [2, 2]))
  select type (z2)
  type is (s2)
    if (any (reshape (z2%i, [4]) /= [1, 2, 3, 4])) stop 3
    if (any (reshape (z2%j, [4]) /= [10, 20, 30, 40])) stop 4
  class default
    stop 5
  end select
  deallocate (z2)
  allocate (z2, source=spread (x, 1, 2))
  select type (z2)
  type is (s2)
    if (any (z2(2,:)%i /= [1, 2, 3, 4])) stop 6
    if (any (z2(1,:)%j /= [10, 20, 30, 40])) stop 7
  class default
    stop 8
  end select
end
