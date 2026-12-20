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
  elemental integer function ej (y)
    class(s), intent(in) :: y
    ej = y%i
    select type (y)
    class is (s2)
      ej = y%i + y%j
    end select
  end
  elemental subroutine sj (y, r)
    class(s), intent(in) :: y
    integer, intent(out) :: r
    r = ej (y)
  end
end

program p
  use m
  implicit none
  class(s), allocatable :: x(:)
  integer :: k, r(3)
  allocate (x(3), source=[(s2(k, 10*k), k = 1, 3)])
  if (any (ej (fs2 (3)) /= [11, 22, 33])) stop 1
  if (any (ej ((x)) /= [11, 22, 33])) stop 2
  if (any (ej (cshift (x, 1)) /= [22, 33, 11])) stop 3
  if (any (ej (reshape (x, [3])) /= [11, 22, 33])) stop 4
  call sj (fs2 (3), r)
  if (any (r /= [11, 22, 33])) stop 5
  call sj ((x), r)
  if (any (r /= [11, 22, 33])) stop 6
  if (any (ej (x(3:1:-1)) /= [33, 22, 11])) stop 7
end
