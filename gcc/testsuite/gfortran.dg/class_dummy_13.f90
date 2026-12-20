! { dg-do compile }
! { dg-options "-fdump-tree-original" }
!
! PR 128761

module m
  implicit none
  type t
    integer :: i
  end type
  type, extends(t) :: u
    integer :: j
  end type
contains
  subroutine az (x)
    class(t) :: x(*)
  end subroutine
  subroutine ae (x)
    class(t) :: x(6)
  end subroutine
  subroutine a3 (x)
    class(t) :: x(2,3,1)
  end subroutine
  function mk () result (r)
    class(t), allocatable :: r(:,:)
    allocate (u :: r(2,3))
  end function
end module

program p
  use m
  implicit none
  type(t) :: w(2,3)
  class(t), allocatable :: c(:,:)
  allocate (u :: c(2,3))
  call az (w)
  call az (c)
  call ae (c)
  call az (mk ())
  call ae (mk ())
  call a3 (c)
end program

! { dg-final { scan-tree-dump-times "class\\.\[0-9\]+\\._data\\.dtype\\.rank = 1;" 5 "original" } }
! { dg-final { scan-tree-dump-not "dtype\\.rank = 3;" "original" } }
