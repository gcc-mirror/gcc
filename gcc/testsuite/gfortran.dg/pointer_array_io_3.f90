! { dg-do compile }
! { dg-options "-fdump-tree-original" }
!
! PR 128722

module m
  implicit none
  type t
    integer, allocatable :: a(:)
    integer :: f(4)
    integer, pointer :: q(:)
  end type
contains
  subroutine s (p)
    type(t), pointer :: p
    write (*, *) p%a
    write (*, *) p%a(1:2)
    write (*, *) p%f(2:3)
    write (*, *) p%q
    write (*, *) p%q(2:)
  end subroutine
end module
! { dg-final { scan-tree-dump-times "_gfortran_transfer_array_write" 3 "original" } }
! { dg-final { scan-tree-dump-times "_gfortran_transfer_array_span_write" 2 "original" } }
