! { dg-do run }
! { dg-options "-fdump-tree-original" }
!
! PR 128722
module m
  implicit none
  type t
    integer :: a
    real :: b
  end type
  type tc
    character(2) :: s
    integer :: k
  end type
  type h_t
    integer, pointer :: p(:)
    character(2), pointer :: c(:)
  end type
  type(t), target :: x(6)
  type(tc), target :: y(6)
contains
  subroutine setup (h)
    type(h_t) :: h
    integer :: i
    x%a = [(i, i = 1, 6)]
    x%b = -1.0
    y%s = ['aa', 'bb', 'cc', 'dd', 'ee', 'ff']
    y%k = -1
    h%p => x%a
    h%c => y%s
  end subroutine
end module

program main
  use m
  implicit none
  type(h_t) :: h, ha(2)
  character(20) :: buf
  call setup (h)
  call setup (ha(2))
  write (buf, '(5I3)') h%p(1:5)
  if (buf /= '  1  2  3  4  5') stop 1
  write (buf, '(5I3)') ha(2)%p(2:6:2)
  if (buf /= '  2  4  6') stop 2
  write (buf, '(5A3)') h%c(2:6)
  if (buf /= ' bb cc dd ee ff') stop 3
  buf = '9 8 7'
  read (buf, *) h%p(1:3)
  if (any (x%a /= [9, 8, 7, 4, 5, 6])) stop 4
  if (any (x%b /= -1.0)) stop 5
end program
! { dg-final { scan-tree-dump-times "_gfortran_transfer_array_span_write" 2 "original" } }
! { dg-final { scan-tree-dump-times "_gfortran_transfer_array_span " 1 "original" } }
! { dg-final { scan-tree-dump-not "_gfortran_transfer_array_write" "original" } }
