! { dg-do compile }
! { dg-options "-fdump-tree-original" }
! 
! RUN: %python %S/test_errors.py %s %flang_fc1 -pedantic -Werror
! PDT sensitivity of FINAL subroutines
!
! Contributed by David Binderman  <dcb314@hotmail.com>
!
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
    ele_cnt = ele_cnt +1
  end
end

program test
  use m
  type(pdt(1)) x1(1)
  type(pdt(2)) x2(1)
  type(pdt(3)) x3(1)
  !PORTABILITY: Variable 'x1([INTEGER(8)::1_8])' has a vector subscript and will
  !be finalized by non-elemental subroutine 'finalarr' [-Wvector-subscript-finalization]
  x1([1]) = pdt(1)(1) ! Used to fail - now calls finalArr
  x2([1]) = pdt(2)(2) ! ok, doesn't match either finalizer
  x3([1]) = pdt(3)(3) ! ok, calls finalElem
  print *, x1%cargo, x2%cargo, x3%cargo
  print *, arr_cnt, ele_cnt
! { dg-final { scan-tree-dump-times "__final_m_PDTpdt_1" 2 "original" } }
! { dg-final { scan-tree-dump-times "__final_m_PDTpdt_2" 0 "original" } }
! { dg-final { scan-tree-dump-times "__final_m_PDTpdt_3" 2 "original" } }
end
