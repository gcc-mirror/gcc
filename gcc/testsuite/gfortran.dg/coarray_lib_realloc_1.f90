! { dg-do compile }
! { dg-options "-fdump-tree-original -fcoarray=lib" }
!
! PR fortran/52052
!
! Test that for CAF components _gfortran_caf_deregister is called
! Test that norealloc happens for CAF components during assignment
!
! x and y are SAVEd, as the object has a coarray potential subobject component
! (C826).  A SAVEd object has no cleanup at the end of the scope, so the
! deregistration is done by the explicit DEALLOCATE of x%caf below.
!
module m
type t
  integer, allocatable :: CAF[:]
  integer, allocatable :: ii
end type t
end module m

subroutine foo()
use m
type(t), save :: x,y
if (allocated(x%caf)) STOP 1
x = y
deallocate (x%caf)
end

! For comp%ii: End of scope of x + y (2x) and for the LHS of the assignment (1x)
! { dg-final { scan-tree-dump-times "__builtin_free" 4 "original" } }

! For comp%CAF:  DEALLOCATE of x%caf (1x) and of y%caf at the end of the
! assignment (1x); no LHS freeing for the CAF in assignment
! { dg-final { scan-tree-dump-times "_gfortran_caf_deregister" 2 "original" } }

! Only malloc "ii":
! { dg-final { scan-tree-dump-times "__builtin_malloc" 4 "original" } }

! But copy "ii" and "CAF":
! { dg-final { scan-tree-dump-times "__builtin_memcpy|= MEM" 5 "original" } }

