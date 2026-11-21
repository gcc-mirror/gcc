! { dg-do compile }
! { dg-options "-fdump-tree-original" }
!
! PR 128763

module m
  type t1(k)
    integer, kind :: k
    character(len=k) :: ch(2)
  end type
  type t2(k1, k2)
    integer, kind :: k1, k2
    character(len=k2+2) :: ch(k1:k2)
  end type
  type t3(k3, k4)
    integer, kind :: k3, k4
    type(t2(k3, k4)) :: c(k3:k4)
  end type
end module

program p
  use m
  type(t1(4)) :: x
  type(t3(2,5)) :: y
  x = t1(4)('HI-PDT')
  y = t3(2,5)(t2(2,5)('HI-PDT'))
end program
! { dg-final { scan-tree-dump-not "__builtin_malloc" "original" } }
