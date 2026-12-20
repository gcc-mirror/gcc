! { dg-do run }
!
! PR 128761

module m1
contains
  subroutine sub (c)
    character(2) :: c
    type :: S
      real :: r
      integer :: n
    end type
    type :: T
      class(S), allocatable :: x
    end type
    type(S) :: Sobj
    Sobj%n = 1
    call pass_it (T(Sobj))
  contains
    subroutine pass_it (foo)
      type(T), intent(in) :: foo
      select type (x => foo%x)
        type is (S)
          c = "S1"
          if (x%n .ne. 1) stop 1
        class default
          stop 2
      end select
    end subroutine
  end subroutine
end module

module m2
contains
  subroutine sub (c)
    character(2) :: c
    type :: S
      logical :: l
      integer :: n
    end type
    type :: T
      class(S), allocatable :: x
    end type
    type(S) :: Sobj
    Sobj%n = 2
    call pass_it (T(Sobj))
  contains
    subroutine pass_it (foo)
      type(T), intent(in) :: foo
      select type (x => foo%x)
        type is (S)
          c = "S2"
          if (x%n .ne. 2) stop 3
        class default
          stop 4
      end select
    end subroutine
  end subroutine
end module

module m3
contains
  subroutine star (k)
    integer :: k
    class(*), pointer :: arg
    allocate (arg, source=1)
    select type (arg)
      type is (integer)
        k = arg
    end select
    deallocate (arg)
  end subroutine
end module

program main
  use m1, only: sub1 => sub
  use m2, only: sub2 => sub
  character(2) :: c
  type :: S
    integer :: n
  end type
  type :: T
    class(*), allocatable :: x
  end type
  type(S) :: Sobj
  c = "  "
  call sub1 (c)
  if (c /= "S1") stop 11
  call sub2 (c)
  if (c /= "S2") stop 12
  Sobj%n = 3
  call pass_it (T(Sobj))
  if (c /= "S3") stop 13
contains
  subroutine pass_it (foo)
    type(T), intent(in) :: foo
    select type (x => foo%x)
      type is (S)
        c = "S3"
        if (x%n .ne. 3) stop 5
      class default
        stop 6
    end select
  end subroutine
end program
