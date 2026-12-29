! { dg-do compile }
!
! PR 129637

type ty(k1)
  integer, kind :: k1
end type
type(ty(2)) :: res
contains
type(ty(2)) function fun ()
  type(ty(2)) :: d1
end
end
