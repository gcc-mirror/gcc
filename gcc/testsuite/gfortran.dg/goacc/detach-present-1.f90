! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Regression test for OpenACC exit data detach/copyout with pointers/allocatables
! (ensuring GOMP_MAP_TO_PSET precedes zero-bias GOMP_MAP_DETACH / GOMP_MAP_POINTER)
! and OpenACC declare present (ensuring force_present, not create/alloc).

subroutine test_oacc_detach_and_present (a, x)
  implicit none
  integer, pointer :: p(:)
  integer, allocatable :: a(:)
  integer :: x(10)
  !$acc declare present(x)

  !$acc exit data detach(p)
  !$acc exit data copyout(a)
  !$acc parallel present(x)
    x(1) = 42
  !$acc end parallel
end subroutine test_oacc_detach_and_present

! { dg-final { scan-tree-dump {#pragma acc data map\(force_present:\*x\) map\(alloc:x \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma acc exit data map\(to:p \[pointer set, len: [0-9]+\]\) map\(detach:\(integer\(kind=4\)\[0:\] \*\) p\.data \[bias: 0\]\);} "original" } }
! { dg-final { scan-tree-dump {#pragma acc exit data map\(from:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma acc parallel map\(force_present:\*x\) map\(alloc:x \[pointer assign, bias: 0\]\)} "original" } }
