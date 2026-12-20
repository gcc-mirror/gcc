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
  type :: T
    class(S), allocatable :: x
  end type
  integer :: k = 0
contains
  subroutine by_dummy (x)
    class(S), intent(in) :: x
    select type (y => x)
      type is (S)
        k = 1
        if (y%n /= 1) stop 1
      type is (S2)
        k = 2
        if (y%n /= 1 .or. y%m /= 2) stop 2
      class default
        stop 3
    end select
  end subroutine
  subroutine by_alloc_dummy (x)
    class(S), allocatable, intent(in) :: x
    select type (y => x)
      type is (S)
        k = 3
        if (y%n /= 1) stop 4
      class default
        stop 5
    end select
  end subroutine
  subroutine by_component (foo)
    type(T), intent(in) :: foo
    select type (y => foo%x)
      type is (S)
        k = 4
        if (y%n /= 1) stop 6
      type is (S2)
        k = 5
        if (y%n /= 1 .or. y%m /= 2) stop 7
      class default
        stop 8
    end select
  end subroutine
end module

program main
  use m
  class(S), allocatable :: a
  call by_dummy (S(1))
  if (k /= 1) stop 11
  call by_dummy (S2(1,2))
  if (k /= 2) stop 12
  a = S(1)
  call by_alloc_dummy (a)
  if (k /= 3) stop 13
  call by_component (T(S(1)))
  if (k /= 4) stop 14
  call by_component (T(S2(1,2)))
  if (k /= 5) stop 15
end program
