! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test map-clause deduplication/merging and stripping of 'always' on
! storage/alloc/release map-types. The latter can be done as 'alloc'
! and 'always, alloc' are semantically identical.

module m
  implicit none
  character(len=:), allocatable :: str2
  !$omp declare target enter(str2)
end module m

subroutine test_map_merge (str)
  use m
  implicit none
  integer :: x, y, z, w, u, v
  character(len=:), allocatable :: str

  ! alloc + release -> storage (alloc on target)
  !$omp target map(alloc: x) map(release: x)
  !$omp end target

  ! always,alloc + alloc -> always stripped and deduplicated
  !$omp target map(always, alloc: y) map(alloc: y)
  !$omp end target

  ! always,alloc on deferred-length string -> always stripped (no always,to length)
  !$omp target map(always, alloc: str2)
  !$omp end target

  !$omp target map(always, alloc: str)
  !$omp end target

  ! to + from -> tofrom
  !$omp target map(to: z) map(from: z)
  !$omp end target

  ! differing 'present' modifier -> not merged
  !$omp target map(present, to: w) map(from: w)
  !$omp end target

  ! differing 'always' modifier -> not merged
  !$omp target map(always, to: u) map(from: u)
  !$omp end target

  ! 'close' modifier ignored during merge -> tofrom
  !$omp target map(close, to: v) map(from: v)
  !$omp end target
end subroutine test_map_merge

! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:x\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:y\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:\*str2 \[len: D\.[0-9]+\]\) map\(alloc:str2 \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(alloc:\*\*str \[len: D\.[0-9]+\]\) map\(alloc:\*str \[pointer assign, bias: 0\]\) map\(alloc:str \[pointer assign, bias: 0\]\)} "original" } }
! { dg-final { scan-tree-dump-times {map\(always,to:} 1 "original" } }
! { dg-final { scan-tree-dump-times {map\(always,to:u} 1 "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(tofrom:z\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(present,to:w\) map\(from:w\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(always,to:u\) map\(from:u\)} "original" } }
! { dg-final { scan-tree-dump {#pragma omp target map\(tofrom:v\)} "original" } }
