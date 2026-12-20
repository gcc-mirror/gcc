! { dg-do run }
!
! PR 128761

module m
  type t
    integer :: i
  end type
  type, extends(t) :: t2
    integer, allocatable :: a(:)
  end type
contains
  elemental subroutine es (a, b)
    class(t), intent(in) :: a
    class(t), intent(inout) :: b
    b%i = 2*a%i
    b%i = b%i + a%i
    select type (b)
    type is (t2)
      select type (a)
      type is (t2)
        b%a = [a%a, a%a]
      end select
    end select
  end
  elemental integer function elen (a)
    class(*), intent(in) :: a
    select type (a)
    type is (character(*))
      elen = len (a)
    class default
      elen = -1
    end select
  end
  function f (u) result (r)
    class(*), intent(in) :: u(:)
    class(*), allocatable :: r(:)
    allocate (r, source=u)
  end
end

program p
  use m
  class(t), allocatable :: y(:)
  class(*), allocatable :: u(:)
  integer :: k

  allocate (y(4), source=t2(0, [1]))
  y%i = [1, 2, 3, 4]
  call es ((y), y)
  if (any (y%i /= [3, 6, 9, 12])) stop 1
  select type (y)
  type is (t2)
    if (any ([(size (y(k)%a), k = 1, 4)] /= 2)) stop 2
  end select
  y%i = [1, 2, 3, 4]
  call es ((y(2:3)), y(2:3))
  if (any (y%i /= [1, 6, 9, 4])) stop 3

  allocate (u, source=['abcd', 'efgh', 'ijkl'])
  if (any (elen (u) /= 4)) stop 4
  if (any (elen ((u)) /= 4)) stop 5
  if (any (elen (cshift (u, 1)) /= 4)) stop 6
  if (any (elen (reshape (u, [3])) /= 4)) stop 7
  if (any (elen (f (u)) /= 4)) stop 8
end
