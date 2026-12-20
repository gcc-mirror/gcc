! { dg-do run }
! { dg-additional-options "-fdump-tree-original" }
!
! PR 128761

module m
  implicit none
  type s
    integer :: m = 0
  end type
  type, extends(s) :: s2
    integer :: k = 0
  end type
  type h
    class(*), allocatable :: u
  end type
contains
  integer function get_a (a)
    class(s), allocatable :: a
    get_a = -1
    select type (a)
    class is (s2)
      get_a = a%m + a%k
    end select
  end
  integer function get_t (b)
    class(s) :: b
    get_t = -1
    select type (b)
    class is (s2)
      get_t = b%m + b%k
    end select
  end
  integer function get_u (c)
    class(*), allocatable :: c
    get_u = -1
    select type (c)
    class is (s2)
      get_u = c%m + c%k
    end select
  end
  integer function get_h (d)
    type(h) :: d
    get_h = -1
    select type (v => d%u)
    class is (s2)
      get_h = v%m + v%k
    end select
  end
end

program p
  use m
  implicit none
  class(s), allocatable :: a
  class(*), allocatable :: c
  type(h) :: d
  allocate (a, source=s2(1, 10))
  allocate (c, source=s2(2, 20))
  allocate (d%u, source=s2(3, 30))
  if (get_a (a) /= 11) stop 1
  if (get_t (a) /= 11) stop 2
  if (get_u (c) /= 22) stop 3
  if (get_h (d) /= 33) stop 4
  deallocate (a)
  allocate (a, source=s(5))
  if (get_a (a) /= -1) stop 5
end
! { dg-final { scan-tree-dump-not "= \\(struct __class_m_S2_t \\*\\) " "original" } }
