! { dg-do run }
! PR fortran/129385
! A type that extends a finalizable PDT and adds no components of its own has
! no namespace of its own.  Its instances must not crash the compiler, and
! must be finalized by the FINAL procedure of the parent.
module m
  type :: pdt(k)
    integer, kind :: k = 4
    integer :: cargo = 1
   contains
    final :: finalArr
  end type
  type, extends(pdt) :: child
  end type
  integer :: arr_cnt = 0
 contains
  subroutine finalArr(x)
    type(pdt(4)), intent(in out) :: x(:)
    arr_cnt = arr_cnt + 1
  end
  subroutine s
    type(child) :: c(2)
    c%cargo = 5
  end subroutine
end module

program p
  use m
  call s
  if (arr_cnt /= 1) stop 1
end
