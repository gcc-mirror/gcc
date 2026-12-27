! { dg-do run }
! PR fortran/129385
! A PDT instance that is not imported by name, but is instantiated from a
! template read from a module, must keep the FINAL procedures that match it.
module m
  type :: pdt(k)
    integer, kind :: k
    integer :: cargo = k
   contains
    final :: finalArr, finalElem
  end type
  integer :: arr_cnt = 0
  integer :: ele_cnt = 0
 contains
  subroutine finalArr(x)
    type(pdt(1)), intent(in out) :: x(:)
    arr_cnt = arr_cnt + 1
  end
  impure elemental subroutine finalElem(x)
    type(pdt(3)), intent(in out) :: x
    x%cargo = 0
    ele_cnt = ele_cnt + 1
  end
end

program p
  use m, only: arr_cnt, ele_cnt, pdt
  type(pdt(1)) :: x1(1)
  x1([1]) = pdt(1)(1)
  if (arr_cnt /= 1) stop 1
  if (ele_cnt /= 0) stop 2
end
