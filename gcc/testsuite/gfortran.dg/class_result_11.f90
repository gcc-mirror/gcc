! { dg-do run }
!
! PR 128761

module m
  type :: S
    integer :: n
  end type
  type, extends(S) :: S2
    integer :: m
  end type
  integer :: k = 0
contains
  subroutine take_arr (x)
    class(S), intent(in) :: x(:)
    select type (x)
      type is (S2)
        k = k + 1
        if (any (x%n /= 1) .or. any (x%m /= 2) .or. size (x) /= 3) stop 1
      class default
        stop 2
    end select
  end subroutine
  subroutine take_rank (x)
    class(S), intent(in) :: x(..)
    select rank (x)
      rank (1)
        select type (x)
          type is (S2)
            k = k + 1
            if (any (x%n /= 1) .or. any (x%m /= 2) .or. size (x) /= 3) stop 3
          class default
            stop 4
        end select
      rank default
        stop 5
    end select
  end subroutine
  subroutine take_star (x)
    class(*), intent(in) :: x(:)
    select type (x)
      type is (S2)
        k = k + 1
        if (any (x%n /= 1) .or. any (x%m /= 2) .or. size (x) /= 3) stop 6
      class default
        stop 7
    end select
  end subroutine
  function fa () result (r)
    class(S2), allocatable :: r(:)
    allocate (r(3), source=S2(1,2))
  end function
end module

program main
  use m
  call take_arr (fa ())
  call take_rank (fa ())
  call take_star (fa ())
  if (k /= 3) stop 10
end program
