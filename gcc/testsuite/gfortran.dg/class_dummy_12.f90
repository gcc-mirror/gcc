! { dg-do run }
! { dg-additional-options "-fcheck=bounds" }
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
  function mk () result (a)
    class(s2), allocatable :: a(:,:)
    integer :: k
    allocate (a(2,3))
    do k = 1, 6
      a(mod (k - 1, 2) + 1, (k - 1) / 2 + 1)%i = k
      a(mod (k - 1, 2) + 1, (k - 1) / 2 + 1)%j = 10*k
    end do
  end function
  subroutine e6 (x, code)
    class(s), intent(in) :: x(6)
    integer, intent(in) :: code
    integer :: k
    do k = 1, 6
      if (x(k)%i /= k) stop code
    end do
  end subroutine
  subroutine e05 (x, code)
    class(s), intent(in) :: x(0:5)
    integer, intent(in) :: code
    integer :: k
    do k = 0, 5
      if (x(k)%i /= k + 1) stop code
    end do
  end subroutine
  subroutine e4 (x, want, code)
    class(s), intent(in) :: x(4)
    integer, intent(in) :: want(4), code
    integer :: k
    do k = 1, 4
      if (x(k)%i /= want(k)) stop code
    end do
  end subroutine
  subroutine az (x, code)
    class(s), intent(in) :: x(*)
    integer, intent(in) :: code
    integer :: k
    do k = 1, 6
      if (x(k)%i /= k) stop code
    end do
    select type (x)
    type is (s2)
      if (x(6)%j /= 60) stop code + 1
    end select
  end subroutine
  subroutine u3 (x, want, code)
    class(*), intent(in) :: x(3)
    integer, intent(in) :: want(3), code
    integer :: k
    do k = 1, 3
      select type (y => x(k))
      class is (s)
        if (y%i /= want(k)) stop code
      class default
        stop code + 1
      end select
    end do
  end subroutine
end module

program p
  use m
  implicit none
  class(s), allocatable :: w(:,:), u(:), z(:)
  type(s) :: t(2,3)
  integer :: k
  allocate (s2 :: w(2,3))
  allocate (u(6), z(0:5))
  do k = 1, 6
    w(mod (k - 1, 2) + 1, (k - 1) / 2 + 1)%i = k
    t(mod (k - 1, 2) + 1, (k - 1) / 2 + 1)%i = k
    u(k)%i = k
    z(k - 1)%i = k
  end do
  select type (w)
  type is (s2)
    w%j = 10*w%i
  end select
  call e6 (w, 1)
  call az (w, 2)
  call e6 (mk (), 4)
  call az (mk (), 5)
  call e4 (w(:,2:3), [3, 4, 5, 6], 7)
  call e6 (z, 8)
  call e05 (u, 9)
  call e6 (t, 10)
  call u3 (u(1:6:2), [1, 3, 5], 11)
  call u3 (z(0:5:2), [1, 3, 5], 12)
  call e4 (u(6:3:-1), [6, 5, 4, 3], 13)
end program
