! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test OpenMP 6.0 'storage' map-type on target, target data, target enter data,
! target exit data, and 'release' map-type on target and target data.

subroutine test_storage_and_release (a, str)
  implicit none
  integer :: x, y
  integer, allocatable :: a(:)
  character(len=:), allocatable :: str

  !$omp target map(storage: x, a, str)
  !$omp end target

  !$omp target data map(storage: x, a)
  !$omp end target data

  !$omp target enter data map(storage: x, a)

  !$omp target exit data map(storage: x, a)

  !$omp target map(release: y, a, str)
  !$omp end target

  !$omp target data map(release: y, a)
  !$omp end target data
end subroutine test_storage_and_release

! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:x\) map\(alloc:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\) map\(alloc:a \[pointer assign, bias: 0\]\) map\(alloc:\*\*str \[len: D\.[0-9]+\]\) map\(alloc:\*str \[pointer assign, bias: 0\]\) map\(alloc:str \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target data map\(alloc:x\) map\(alloc:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\) map\(alloc:a \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target enter data map\(alloc:x\) map\(alloc:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\) map\(alloc:a \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target exit data map\(release:x\) map\(release:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(release:\*a \[len: [0-9]+\]\) map\(release:a \[len: [0-9]+\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:y\) map\(alloc:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\) map\(alloc:a \[pointer assign, bias: 0\]\) map\(alloc:\*\*str \[len: D\.[0-9]+\]\) map\(alloc:\*str \[pointer assign, bias: 0\]\) map\(alloc:str \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target data map\(alloc:y\) map\(alloc:\*\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[len: D\.[0-9]+\]\) map\(to:\*a \[pointer set, len: [0-9]+\]\) map\(alloc:\(integer\(kind=4\)\[0:\] \* restrict\) a->data \[pointer assign, bias: 0\]\) map\(alloc:a \[pointer assign, bias: 0\]\)} "original" } }
