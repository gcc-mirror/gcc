! { dg-do run }
!
! PR 128771
module m1
  type ty0(k1,k2)
    integer, kind :: k1,k2
    character :: arr2(3) = [character(k2,k1)::'A','B','C']
  end type

  type ty1(k1,k2)
    integer, kind :: k1,k2
    character :: arr2(3) = [character(2,1)::'A','B','C']
  end type

  type (ty0(1,1)) :: obj4
  type (ty1(2,1)) :: obj5
end module m1

use m1, only: aa=>obj5
use m1
if (any(aa%arr2 .ne. ['A','B','C'])) stop 1
if (any(obj4%arr2 .ne. ['A','B','C'])) stop 2
end
