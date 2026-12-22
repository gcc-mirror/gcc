! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Check whether map-type decay is handled correctly 

! NOTE that especially 'delete' other than with 'storage' on map exiting
! while 'present' on map exiting.


! Implemented is 5.2 w/o 'iterator' and w/o always + delete

! OpenMP 5.1: alloc, to, from, tofrom  [i.e. not delete/release]
! modifier:  always, close

! OpenMP 5.2: 
! * map type: Neither the release or delete map-type may be speciﬁed on any map clause
! * modifier -> + present, iterator

! OpenMP 6.x
! * map type: from, storage, to, tofrom
! * modifier: always, close, present, self, ref_{ptee,ptr,ptr_ptee}, delete, mapper, iterator

! Not all are supported (currently)

module m
  implicit none
  type t
    integer :: v_alloc, v_delete, v_release, v_to, v_from, v_tofrom
    integer :: v_always_alloc, v_always_delete, v_always_release, v_always_to, v_always_from, v_always_tofrom
    integer :: v_present_alloc, v_present_delete, v_present_release, v_present_to, v_present_from, v_present_tofrom
    integer :: v_always_present_alloc, v_always_present_delete, v_always_present_release, v_always_present_to, v_always_present_from, v_always_present_tofrom
  end type t

  !$omp declare mapper(t :: s)  &
  !$omp         map(close, alloc: s%v_alloc) &
  !$omp         map(close, delete: s%v_delete) &
  !$omp         map(close, release: s%v_release) &
  !$omp         map(close, to: s%v_to) &
  !$omp         map(close, from: s%v_from) &
  !$omp         map(close, tofrom: s%v_tofrom) &

  !$omp         map(close, always, alloc: s%v_always_alloc) &
  !$omp         map(close, always, release: s%v_always_release) &
  !$omp         map(close, always, delete: s%v_always_delete) &
  !$omp         map(close, always, to: s%v_always_to) &
  !$omp         map(close, always, from: s%v_always_from) &
  !$omp         map(close, always, tofrom: s%v_always_tofrom) &

  !$omp         map(close, present, alloc: s%v_present_alloc) &
  !!$omp         map(close, present, release: s%v_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, present, delete: s%v_present_delete) &  ! PR 129547 - sorry, present + delete
  !$omp         map(close, present, to: s%v_present_to) &
  !$omp         map(close, present, from: s%v_present_from) &
  !$omp         map(close, present, tofrom: s%v_present_tofrom) &

  !$omp         map(close, always, present, alloc: s%v_always_present_alloc) &
  !!$omp         map(close, always, present, release: s%v_always_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, always, present, delete: s%v_always_present_delete) &  ! PR 129547 - sorry, present + delete
  !$omp         map(close, always, present, to: s%v_always_present_to) &
  !$omp         map(close, always, present, from: s%v_always_present_from) &
  !$omp         map(close, always, present, tofrom: s%v_always_present_tofrom)

!!!! The same, but avoiding 'delete' on target entering + target/target data

  !$omp declare mapper(map_entering : t :: s)  &
  !$omp         map(close, alloc: s%v_alloc) &
!  !$omp         map(close, delete: s%v_delete) &
  !$omp         map(close, release: s%v_release) &
  !$omp         map(close, to: s%v_to) &
  !$omp         map(close, from: s%v_from) &
  !$omp         map(close, tofrom: s%v_tofrom) &

  !$omp         map(close, always, alloc: s%v_always_alloc) &
  !$omp         map(close, always, release: s%v_always_release) &
!  !$omp         map(close, always, delete: s%v_always_delete) &
  !$omp         map(close, always, to: s%v_always_to) &
  !$omp         map(close, always, from: s%v_always_from) &
  !$omp         map(close, always, tofrom: s%v_always_tofrom) &

  !$omp         map(close, present, alloc: s%v_present_alloc) &
  !!$omp         map(close, present, release: s%v_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, present, delete: s%v_present_delete) &  ! PR 129547 - sorry, present + delete
  !$omp         map(close, present, to: s%v_present_to) &
  !$omp         map(close, present, from: s%v_present_from) &
  !$omp         map(close, present, tofrom: s%v_present_tofrom) &

  !$omp         map(close, always, present, alloc: s%v_always_present_alloc) &
  !!$omp         map(close, always, present, release: s%v_always_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, always, present, delete: s%v_always_present_delete) &  ! PR 129547 - sorry, present + delete
  !$omp         map(close, always, present, to: s%v_always_present_to) &
  !$omp         map(close, always, present, from: s%v_always_present_from) &
  !$omp         map(close, always, present, tofrom: s%v_always_present_tofrom)

!!!! The same, but avoiding 'present' on target exiting

  !$omp declare mapper(map_exiting : t :: s)  &
  !$omp         map(close, alloc: s%v_alloc) &
  !$omp         map(close, delete: s%v_delete) &
  !$omp         map(close, release: s%v_release) &
  !$omp         map(close, to: s%v_to) &
  !$omp         map(close, from: s%v_from) &
  !$omp         map(close, tofrom: s%v_tofrom) &

  !$omp         map(close, always, alloc: s%v_always_alloc) &
  !$omp         map(close, always, release: s%v_always_release) &
  !$omp         map(close, always, delete: s%v_always_delete) &
  !$omp         map(close, always, to: s%v_always_to) &
  !$omp         map(close, always, from: s%v_always_from) &
  !$omp         map(close, always, tofrom: s%v_always_tofrom) ! &

!  !$omp         map(close, present, alloc: s%v_present_alloc) &
  !!$omp         map(close, present, release: s%v_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, present, delete: s%v_present_delete) &  ! PR 129547 - sorry, present + delete
!  !$omp         map(close, present, to: s%v_present_to) &
!  !$omp         map(close, present, from: s%v_present_from) &
!  !$omp         map(close, present, tofrom: s%v_present_tofrom) &

!  !$omp         map(close, always, present, alloc: s%v_always_present_alloc) &
  !!$omp         map(close, always, present, release: s%v_always_present_release) &  ! PR 129547 - sorry, present + release
  !!$omp         map(close, always, present, delete: s%v_always_present_delete) &  ! PR 129547 - sorry, present + delete
!  !$omp         map(close, always, present, to: s%v_always_present_to) &
!  !$omp         map(close, always, present, from: s%v_always_present_from) &
!  !$omp         map(close, always, present, tofrom: s%v_always_present_tofrom)

end module m

use m
implicit none
type(t) :: dt_alloc
type(t) :: dt_delete
type(t) :: dt_release
type(t) :: dt_to
type(t) :: dt_from
type(t) :: dt_tofrom

type(t) :: dt_always_alloc
type(t) :: dt_always_delete
type(t) :: dt_always_release
type(t) :: dt_always_to
type(t) :: dt_always_from
type(t) :: dt_always_tofrom

type(t) :: dt_present_alloc
!type(t) :: dt_present_delete  ! PR 129547 - sorry, present + release
!type(t) :: dt_present_release  ! PR 129547 - sorry, present + release
type(t) :: dt_present_to
type(t) :: dt_present_from
type(t) :: dt_present_tofrom

type(t) :: dt_always_present_alloc
!type(t) :: dt_always_present_delete  ! PR 129547 - sorry, present + release
!type(t) :: dt_always_present_release  ! PR 129547 - sorry, present + release
type(t) :: dt_always_present_to
type(t) :: dt_always_present_from
type(t) :: dt_always_present_tofrom


! target ENTER DATA
! map entering -> no delete + release + from

! FIXME: uses mapper because 'delete' on 'target enter data' is not yet handled

!$omp target enter data map(mapper(map_entering), alloc: dt_alloc)
!$omp target enter data map(mapper(map_entering), to: dt_to)
!$omp target enter data map(mapper(map_entering), tofrom: dt_tofrom)

!$omp target enter data map(mapper(map_entering), always,alloc: dt_always_alloc)
!$omp target enter data map(mapper(map_entering), always,to: dt_always_to)
!$omp target enter data map(mapper(map_entering), always,tofrom: dt_always_tofrom)

!$omp target enter data map(mapper(map_entering), present, alloc: dt_present_alloc)
!$omp target enter data map(mapper(map_entering), present,to: dt_present_to)
!$omp target enter data map(mapper(map_entering), present,tofrom: dt_present_tofrom)

!$omp target enter data map(mapper(map_entering), always,present,alloc: dt_always_present_alloc)
!$omp target enter data map(mapper(map_entering), always,present,to: dt_always_present_to)
!$omp target enter data map(mapper(map_entering), always,present,tofrom: dt_always_present_tofrom)


! target EXIT DATA
! map exiting -> no alloc + to

! FIXME: uses mapper because 'present' on 'target exit data' is not yet handled

!$omp target exit data map(mapper(map_exiting), release: dt_release)
!$omp target exit data map(mapper(map_exiting), delete: dt_delete)
!$omp target exit data map(mapper(map_exiting), from: dt_from)
!$omp target exit data map(mapper(map_exiting), tofrom: dt_tofrom)

!$omp target exit data map(mapper(map_exiting), always,release: dt_always_release)
!$omp target exit data map(mapper(map_exiting), always,delete: dt_always_delete)
!$omp target exit data map(mapper(map_exiting), always,from: dt_always_from)
!$omp target exit data map(mapper(map_exiting), always,tofrom: dt_always_tofrom)

!!$omp target exit data map(present, release: dt_present_release)  ! PR 129547 - sorry, present + release
!!$omp target exit data map(present, delete: dt_present_delete)  ! PR 129547 - sorry, present + delete
!!$omp target exit data map(present,from: dt_present_from)
!!$omp target exit data map(present,tofrom: dt_present_tofrom)

!!$omp target exit data map(always,present,release: dt_always_present_release)  ! PR 129547 - sorry, present + release
!!$omp target exit data map(always,present,delete: dt_always_present_delete)  ! PR 129547 - sorry, present + delete
!!$omp target exit data map(always,present,from: dt_always_present_from)
!!$omp target exit data map(always,present,tofrom: dt_always_present_tofrom)


! target DATA

! FIXME: uses mapper because 'delete' on 'target data' is not yet handled

!$omp target data map(mapper(map_entering), alloc: dt_alloc)
  block; end block
!!$omp target data map(release: dt_release)  ! not implemented
  block; end block
!!$omp target data map(delete: dt_delete)  ! not implemented
  block; end block
!$omp target data map(mapper(map_entering), to: dt_to)
  block; end block
!$omp target data map(mapper(map_entering), from: dt_from)
  block; end block
!$omp target data map(mapper(map_entering), tofrom: dt_tofrom)
  block; end block

!$omp target data map(mapper(map_entering), always,alloc: dt_always_alloc)
  block; end block
!!$omp target data map(always,release: dt_always_release) ! not implemented
  block; end block
!!$omp target data map(always,delete: dt_always_delete) ! not implemented
  block; end block
!$omp target data map(mapper(map_entering), always,to: dt_always_to)
  block; end block
!$omp target data map(mapper(map_entering), always,from: dt_always_from)
  block; end block
!$omp target data map(mapper(map_entering), always,tofrom: dt_always_tofrom)
  block; end block

!$omp target data map(mapper(map_entering), present, alloc: dt_present_alloc)
  block; end block
!!$omp target data map(present, release: dt_present_release)  ! PR 129547 - sorry, present + release
  block; end block
!!$omp target data map(present, delete: dt_present_delete)  ! PR 129547 - sorry, present + delete
  block; end block
!$omp target data map(mapper(map_entering), present,to: dt_present_to)
  block; end block
!$omp target data map(mapper(map_entering), present,from: dt_present_from)
  block; end block
!$omp target data map(mapper(map_entering), present,tofrom: dt_present_tofrom)
  block; end block

!$omp target data map(mapper(map_entering), always,present,alloc: dt_always_present_alloc)
  block; end block
!!$omp target data map(always,present,release: dt_always_present_release)  ! PR 129547 - sorry, present + release
  block; end block
!!$omp target data map(always,present,delete: dt_always_present_delete)  ! PR 129547 - sorry, present + delete
  block; end block
!$omp target data map(mapper(map_entering), always,present,to: dt_always_present_to)
  block; end block
!$omp target data map(mapper(map_entering), always,present,from: dt_always_present_from)
  block; end block
!$omp target data map(mapper(map_entering), always,present,tofrom: dt_always_present_tofrom)
  block; end block

end

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_alloc\.v_alloc\\) map\\(alloc:dt_alloc\.v_release\\) map\\(alloc:dt_alloc\.v_to\\) map\\(alloc:dt_alloc\.v_from\\) map\\(alloc:dt_alloc\.v_tofrom\\) map\\(alloc:dt_alloc\.v_always_alloc\\) map\\(alloc:dt_alloc\.v_always_release\\) map\\(alloc:dt_alloc\.v_always_to\\) map\\(alloc:dt_alloc\.v_always_from\\) map\\(alloc:dt_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_alloc\.v_present_alloc\\) map\\(present,alloc:dt_alloc\.v_present_to\\) map\\(present,alloc:dt_alloc\.v_present_from\\) map\\(present,alloc:dt_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_alloc\.v_always_present_to\\) map\\(present,alloc:dt_alloc\.v_always_present_from\\) map\\(present,alloc:dt_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_to\.v_alloc\\) map\\(alloc:dt_to\.v_release\\) map\\(to:dt_to\.v_to\\) map\\(alloc:dt_to\.v_from\\) map\\(to:dt_to\.v_tofrom\\) map\\(alloc:dt_to\.v_always_alloc\\) map\\(alloc:dt_to\.v_always_release\\) map\\(always,to:dt_to\.v_always_to\\) map\\(alloc:dt_to\.v_always_from\\) map\\(always,to:dt_to\.v_always_tofrom\\) map\\(present,alloc:dt_to\.v_present_alloc\\) map\\(present,to:dt_to\.v_present_to\\) map\\(present,alloc:dt_to\.v_present_from\\) map\\(present,to:dt_to\.v_present_tofrom\\) map\\(present,alloc:dt_to\.v_always_present_alloc\\) map\\(always,present,to:dt_to\.v_always_present_to\\) map\\(present,alloc:dt_to\.v_always_present_from\\) map\\(always,present,to:dt_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_tofrom\.v_alloc\\) map\\(alloc:dt_tofrom\.v_release\\) map\\(to:dt_tofrom\.v_to\\) map\\(alloc:dt_tofrom\.v_from\\) map\\(to:dt_tofrom\.v_tofrom\\) map\\(alloc:dt_tofrom\.v_always_alloc\\) map\\(alloc:dt_tofrom\.v_always_release\\) map\\(always,to:dt_tofrom\.v_always_to\\) map\\(alloc:dt_tofrom\.v_always_from\\) map\\(always,to:dt_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_tofrom\.v_present_alloc\\) map\\(present,to:dt_tofrom\.v_present_to\\) map\\(present,alloc:dt_tofrom\.v_present_from\\) map\\(present,to:dt_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_tofrom\.v_always_present_to\\) map\\(present,alloc:dt_tofrom\.v_always_present_from\\) map\\(always,present,to:dt_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_always_alloc\.v_alloc\\) map\\(alloc:dt_always_alloc\.v_release\\) map\\(alloc:dt_always_alloc\.v_to\\) map\\(alloc:dt_always_alloc\.v_from\\) map\\(alloc:dt_always_alloc\.v_tofrom\\) map\\(alloc:dt_always_alloc\.v_always_alloc\\) map\\(alloc:dt_always_alloc\.v_always_release\\) map\\(alloc:dt_always_alloc\.v_always_to\\) map\\(alloc:dt_always_alloc\.v_always_from\\) map\\(alloc:dt_always_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_always_alloc\.v_present_alloc\\) map\\(present,alloc:dt_always_alloc\.v_present_to\\) map\\(present,alloc:dt_always_alloc\.v_present_from\\) map\\(present,alloc:dt_always_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_always_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_always_alloc\.v_always_present_to\\) map\\(present,alloc:dt_always_alloc\.v_always_present_from\\) map\\(present,alloc:dt_always_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_always_to\.v_alloc\\) map\\(alloc:dt_always_to\.v_release\\) map\\(always,to:dt_always_to\.v_to\\) map\\(alloc:dt_always_to\.v_from\\) map\\(always,to:dt_always_to\.v_tofrom\\) map\\(alloc:dt_always_to\.v_always_alloc\\) map\\(alloc:dt_always_to\.v_always_release\\) map\\(always,to:dt_always_to\.v_always_to\\) map\\(alloc:dt_always_to\.v_always_from\\) map\\(always,to:dt_always_to\.v_always_tofrom\\) map\\(present,alloc:dt_always_to\.v_present_alloc\\) map\\(always,present,to:dt_always_to\.v_present_to\\) map\\(present,alloc:dt_always_to\.v_present_from\\) map\\(always,present,to:dt_always_to\.v_present_tofrom\\) map\\(present,alloc:dt_always_to\.v_always_present_alloc\\) map\\(always,present,to:dt_always_to\.v_always_present_to\\) map\\(present,alloc:dt_always_to\.v_always_present_from\\) map\\(always,present,to:dt_always_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(alloc:dt_always_tofrom\.v_alloc\\) map\\(alloc:dt_always_tofrom\.v_release\\) map\\(always,to:dt_always_tofrom\.v_to\\) map\\(alloc:dt_always_tofrom\.v_from\\) map\\(always,to:dt_always_tofrom\.v_tofrom\\) map\\(alloc:dt_always_tofrom\.v_always_alloc\\) map\\(alloc:dt_always_tofrom\.v_always_release\\) map\\(always,to:dt_always_tofrom\.v_always_to\\) map\\(alloc:dt_always_tofrom\.v_always_from\\) map\\(always,to:dt_always_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_always_tofrom\.v_present_alloc\\) map\\(always,present,to:dt_always_tofrom\.v_present_to\\) map\\(present,alloc:dt_always_tofrom\.v_present_from\\) map\\(always,present,to:dt_always_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_always_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_always_tofrom\.v_always_present_to\\) map\\(present,alloc:dt_always_tofrom\.v_always_present_from\\) map\\(always,present,to:dt_always_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_present_alloc\.v_alloc\\) map\\(present,alloc:dt_present_alloc\.v_release\\) map\\(present,alloc:dt_present_alloc\.v_to\\) map\\(present,alloc:dt_present_alloc\.v_from\\) map\\(present,alloc:dt_present_alloc\.v_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_always_alloc\\) map\\(present,alloc:dt_present_alloc\.v_always_release\\) map\\(present,alloc:dt_present_alloc\.v_always_to\\) map\\(present,alloc:dt_present_alloc\.v_always_from\\) map\\(present,alloc:dt_present_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_present_alloc\\) map\\(present,alloc:dt_present_alloc\.v_present_to\\) map\\(present,alloc:dt_present_alloc\.v_present_from\\) map\\(present,alloc:dt_present_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_present_alloc\.v_always_present_to\\) map\\(present,alloc:dt_present_alloc\.v_always_present_from\\) map\\(present,alloc:dt_present_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_present_to\.v_alloc\\) map\\(present,alloc:dt_present_to\.v_release\\) map\\(present,to:dt_present_to\.v_to\\) map\\(present,alloc:dt_present_to\.v_from\\) map\\(present,to:dt_present_to\.v_tofrom\\) map\\(present,alloc:dt_present_to\.v_always_alloc\\) map\\(present,alloc:dt_present_to\.v_always_release\\) map\\(always,present,to:dt_present_to\.v_always_to\\) map\\(present,alloc:dt_present_to\.v_always_from\\) map\\(always,present,to:dt_present_to\.v_always_tofrom\\) map\\(present,alloc:dt_present_to\.v_present_alloc\\) map\\(present,to:dt_present_to\.v_present_to\\) map\\(present,alloc:dt_present_to\.v_present_from\\) map\\(present,to:dt_present_to\.v_present_tofrom\\) map\\(present,alloc:dt_present_to\.v_always_present_alloc\\) map\\(always,present,to:dt_present_to\.v_always_present_to\\) map\\(present,alloc:dt_present_to\.v_always_present_from\\) map\\(always,present,to:dt_present_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_present_tofrom\.v_alloc\\) map\\(present,alloc:dt_present_tofrom\.v_release\\) map\\(present,to:dt_present_tofrom\.v_to\\) map\\(present,alloc:dt_present_tofrom\.v_from\\) map\\(present,to:dt_present_tofrom\.v_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_always_alloc\\) map\\(present,alloc:dt_present_tofrom\.v_always_release\\) map\\(always,present,to:dt_present_tofrom\.v_always_to\\) map\\(present,alloc:dt_present_tofrom\.v_always_from\\) map\\(always,present,to:dt_present_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_present_alloc\\) map\\(present,to:dt_present_tofrom\.v_present_to\\) map\\(present,alloc:dt_present_tofrom\.v_present_from\\) map\\(present,to:dt_present_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_present_tofrom\.v_always_present_to\\) map\\(present,alloc:dt_present_tofrom\.v_always_present_from\\) map\\(always,present,to:dt_present_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_always_present_alloc\.v_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_release\\) map\\(present,alloc:dt_always_present_alloc\.v_to\\) map\\(present,alloc:dt_always_present_alloc\.v_from\\) map\\(present,alloc:dt_always_present_alloc\.v_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_always_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_always_release\\) map\\(present,alloc:dt_always_present_alloc\.v_always_to\\) map\\(present,alloc:dt_always_present_alloc\.v_always_from\\) map\\(present,alloc:dt_always_present_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_present_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_present_to\\) map\\(present,alloc:dt_always_present_alloc\.v_present_from\\) map\\(present,alloc:dt_always_present_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_to\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_from\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_always_present_to\.v_alloc\\) map\\(present,alloc:dt_always_present_to\.v_release\\) map\\(always,present,to:dt_always_present_to\.v_to\\) map\\(present,alloc:dt_always_present_to\.v_from\\) map\\(always,present,to:dt_always_present_to\.v_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_always_alloc\\) map\\(present,alloc:dt_always_present_to\.v_always_release\\) map\\(always,present,to:dt_always_present_to\.v_always_to\\) map\\(present,alloc:dt_always_present_to\.v_always_from\\) map\\(always,present,to:dt_always_present_to\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_present_alloc\\) map\\(always,present,to:dt_always_present_to\.v_present_to\\) map\\(present,alloc:dt_always_present_to\.v_present_from\\) map\\(always,present,to:dt_always_present_to\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_always_present_alloc\\) map\\(always,present,to:dt_always_present_to\.v_always_present_to\\) map\\(present,alloc:dt_always_present_to\.v_always_present_from\\) map\\(always,present,to:dt_always_present_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(present,alloc:dt_always_present_tofrom\.v_alloc\\) map\\(present,alloc:dt_always_present_tofrom\.v_release\\) map\\(always,present,to:dt_always_present_tofrom\.v_to\\) map\\(present,alloc:dt_always_present_tofrom\.v_from\\) map\\(always,present,to:dt_always_present_tofrom\.v_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_alloc\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_release\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_to\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_from\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_present_alloc\\) map\\(always,present,to:dt_always_present_tofrom\.v_present_to\\) map\\(present,alloc:dt_always_present_tofrom\.v_present_from\\) map\\(always,present,to:dt_always_present_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_present_to\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_present_from\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_release\.v_alloc\\) map\\(delete:dt_release\.v_delete\\) map\\(release:dt_release\.v_release\\) map\\(release:dt_release\.v_to\\) map\\(release:dt_release\.v_from\\) map\\(release:dt_release\.v_tofrom\\) map\\(release:dt_release\.v_always_alloc\\) map\\(release:dt_release\.v_always_release\\) map\\(delete:dt_release\.v_always_delete\\) map\\(release:dt_release\.v_always_to\\) map\\(release:dt_release\.v_always_from\\) map\\(release:dt_release\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(delete:dt_delete\.v_alloc\\) map\\(delete:dt_delete\.v_delete\\) map\\(delete:dt_delete\.v_release\\) map\\(delete:dt_delete\.v_to\\) map\\(delete:dt_delete\.v_from\\) map\\(delete:dt_delete\.v_tofrom\\) map\\(delete:dt_delete\.v_always_alloc\\) map\\(delete:dt_delete\.v_always_release\\) map\\(delete:dt_delete\.v_always_delete\\) map\\(delete:dt_delete\.v_always_to\\) map\\(delete:dt_delete\.v_always_from\\) map\\(delete:dt_delete\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_from\.v_alloc\\) map\\(delete:dt_from\.v_delete\\) map\\(release:dt_from\.v_release\\) map\\(release:dt_from\.v_to\\) map\\(from:dt_from\.v_from\\) map\\(from:dt_from\.v_tofrom\\) map\\(release:dt_from\.v_always_alloc\\) map\\(release:dt_from\.v_always_release\\) map\\(delete:dt_from\.v_always_delete\\) map\\(release:dt_from\.v_always_to\\) map\\(always,from:dt_from\.v_always_from\\) map\\(always,from:dt_from\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_tofrom\.v_alloc\\) map\\(delete:dt_tofrom\.v_delete\\) map\\(release:dt_tofrom\.v_release\\) map\\(release:dt_tofrom\.v_to\\) map\\(from:dt_tofrom\.v_from\\) map\\(from:dt_tofrom\.v_tofrom\\) map\\(release:dt_tofrom\.v_always_alloc\\) map\\(release:dt_tofrom\.v_always_release\\) map\\(delete:dt_tofrom\.v_always_delete\\) map\\(release:dt_tofrom\.v_always_to\\) map\\(always,from:dt_tofrom\.v_always_from\\) map\\(always,from:dt_tofrom\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_always_release\.v_alloc\\) map\\(delete:dt_always_release\.v_delete\\) map\\(release:dt_always_release\.v_release\\) map\\(release:dt_always_release\.v_to\\) map\\(release:dt_always_release\.v_from\\) map\\(release:dt_always_release\.v_tofrom\\) map\\(release:dt_always_release\.v_always_alloc\\) map\\(release:dt_always_release\.v_always_release\\) map\\(delete:dt_always_release\.v_always_delete\\) map\\(release:dt_always_release\.v_always_to\\) map\\(release:dt_always_release\.v_always_from\\) map\\(release:dt_always_release\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(delete:dt_always_delete\.v_alloc\\) map\\(delete:dt_always_delete\.v_delete\\) map\\(delete:dt_always_delete\.v_release\\) map\\(delete:dt_always_delete\.v_to\\) map\\(delete:dt_always_delete\.v_from\\) map\\(delete:dt_always_delete\.v_tofrom\\) map\\(delete:dt_always_delete\.v_always_alloc\\) map\\(delete:dt_always_delete\.v_always_release\\) map\\(delete:dt_always_delete\.v_always_delete\\) map\\(delete:dt_always_delete\.v_always_to\\) map\\(delete:dt_always_delete\.v_always_from\\) map\\(delete:dt_always_delete\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_always_from\.v_alloc\\) map\\(delete:dt_always_from\.v_delete\\) map\\(release:dt_always_from\.v_release\\) map\\(release:dt_always_from\.v_to\\) map\\(always,from:dt_always_from\.v_from\\) map\\(always,from:dt_always_from\.v_tofrom\\) map\\(release:dt_always_from\.v_always_alloc\\) map\\(release:dt_always_from\.v_always_release\\) map\\(delete:dt_always_from\.v_always_delete\\) map\\(release:dt_always_from\.v_always_to\\) map\\(always,from:dt_always_from\.v_always_from\\) map\\(always,from:dt_always_from\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(release:dt_always_tofrom\.v_alloc\\) map\\(delete:dt_always_tofrom\.v_delete\\) map\\(release:dt_always_tofrom\.v_release\\) map\\(release:dt_always_tofrom\.v_to\\) map\\(always,from:dt_always_tofrom\.v_from\\) map\\(always,from:dt_always_tofrom\.v_tofrom\\) map\\(release:dt_always_tofrom\.v_always_alloc\\) map\\(release:dt_always_tofrom\.v_always_release\\) map\\(delete:dt_always_tofrom\.v_always_delete\\) map\\(release:dt_always_tofrom\.v_always_to\\) map\\(always,from:dt_always_tofrom\.v_always_from\\) map\\(always,from:dt_always_tofrom\.v_always_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_alloc\.v_alloc\\) map\\(alloc:dt_alloc\.v_release\\) map\\(alloc:dt_alloc\.v_to\\) map\\(alloc:dt_alloc\.v_from\\) map\\(alloc:dt_alloc\.v_tofrom\\) map\\(alloc:dt_alloc\.v_always_alloc\\) map\\(alloc:dt_alloc\.v_always_release\\) map\\(alloc:dt_alloc\.v_always_to\\) map\\(alloc:dt_alloc\.v_always_from\\) map\\(alloc:dt_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_alloc\.v_present_alloc\\) map\\(present,alloc:dt_alloc\.v_present_to\\) map\\(present,alloc:dt_alloc\.v_present_from\\) map\\(present,alloc:dt_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_alloc\.v_always_present_to\\) map\\(present,alloc:dt_alloc\.v_always_present_from\\) map\\(present,alloc:dt_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_to\.v_alloc\\) map\\(alloc:dt_to\.v_release\\) map\\(to:dt_to\.v_to\\) map\\(alloc:dt_to\.v_from\\) map\\(to:dt_to\.v_tofrom\\) map\\(alloc:dt_to\.v_always_alloc\\) map\\(alloc:dt_to\.v_always_release\\) map\\(always,to:dt_to\.v_always_to\\) map\\(alloc:dt_to\.v_always_from\\) map\\(always,to:dt_to\.v_always_tofrom\\) map\\(present,alloc:dt_to\.v_present_alloc\\) map\\(present,to:dt_to\.v_present_to\\) map\\(present,alloc:dt_to\.v_present_from\\) map\\(present,to:dt_to\.v_present_tofrom\\) map\\(present,alloc:dt_to\.v_always_present_alloc\\) map\\(always,present,to:dt_to\.v_always_present_to\\) map\\(present,alloc:dt_to\.v_always_present_from\\) map\\(always,present,to:dt_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_from\.v_alloc\\) map\\(alloc:dt_from\.v_release\\) map\\(alloc:dt_from\.v_to\\) map\\(from:dt_from\.v_from\\) map\\(from:dt_from\.v_tofrom\\) map\\(alloc:dt_from\.v_always_alloc\\) map\\(alloc:dt_from\.v_always_release\\) map\\(alloc:dt_from\.v_always_to\\) map\\(always,from:dt_from\.v_always_from\\) map\\(always,from:dt_from\.v_always_tofrom\\) map\\(present,alloc:dt_from\.v_present_alloc\\) map\\(present,alloc:dt_from\.v_present_to\\) map\\(present,from:dt_from\.v_present_from\\) map\\(present,from:dt_from\.v_present_tofrom\\) map\\(present,alloc:dt_from\.v_always_present_alloc\\) map\\(present,alloc:dt_from\.v_always_present_to\\) map\\(always,present,from:dt_from\.v_always_present_from\\) map\\(always,present,from:dt_from\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_tofrom\.v_alloc\\) map\\(alloc:dt_tofrom\.v_release\\) map\\(to:dt_tofrom\.v_to\\) map\\(from:dt_tofrom\.v_from\\) map\\(tofrom:dt_tofrom\.v_tofrom\\) map\\(alloc:dt_tofrom\.v_always_alloc\\) map\\(alloc:dt_tofrom\.v_always_release\\) map\\(always,to:dt_tofrom\.v_always_to\\) map\\(always,from:dt_tofrom\.v_always_from\\) map\\(always,tofrom:dt_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_tofrom\.v_present_alloc\\) map\\(present,to:dt_tofrom\.v_present_to\\) map\\(present,from:dt_tofrom\.v_present_from\\) map\\(present,tofrom:dt_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_tofrom\.v_always_present_to\\) map\\(always,present,from:dt_tofrom\.v_always_present_from\\) map\\(always,present,tofrom:dt_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_always_alloc\.v_alloc\\) map\\(alloc:dt_always_alloc\.v_release\\) map\\(alloc:dt_always_alloc\.v_to\\) map\\(alloc:dt_always_alloc\.v_from\\) map\\(alloc:dt_always_alloc\.v_tofrom\\) map\\(alloc:dt_always_alloc\.v_always_alloc\\) map\\(alloc:dt_always_alloc\.v_always_release\\) map\\(alloc:dt_always_alloc\.v_always_to\\) map\\(alloc:dt_always_alloc\.v_always_from\\) map\\(alloc:dt_always_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_always_alloc\.v_present_alloc\\) map\\(present,alloc:dt_always_alloc\.v_present_to\\) map\\(present,alloc:dt_always_alloc\.v_present_from\\) map\\(present,alloc:dt_always_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_always_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_always_alloc\.v_always_present_to\\) map\\(present,alloc:dt_always_alloc\.v_always_present_from\\) map\\(present,alloc:dt_always_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_always_to\.v_alloc\\) map\\(alloc:dt_always_to\.v_release\\) map\\(always,to:dt_always_to\.v_to\\) map\\(alloc:dt_always_to\.v_from\\) map\\(always,to:dt_always_to\.v_tofrom\\) map\\(alloc:dt_always_to\.v_always_alloc\\) map\\(alloc:dt_always_to\.v_always_release\\) map\\(always,to:dt_always_to\.v_always_to\\) map\\(alloc:dt_always_to\.v_always_from\\) map\\(always,to:dt_always_to\.v_always_tofrom\\) map\\(present,alloc:dt_always_to\.v_present_alloc\\) map\\(always,present,to:dt_always_to\.v_present_to\\) map\\(present,alloc:dt_always_to\.v_present_from\\) map\\(always,present,to:dt_always_to\.v_present_tofrom\\) map\\(present,alloc:dt_always_to\.v_always_present_alloc\\) map\\(always,present,to:dt_always_to\.v_always_present_to\\) map\\(present,alloc:dt_always_to\.v_always_present_from\\) map\\(always,present,to:dt_always_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_always_from\.v_alloc\\) map\\(alloc:dt_always_from\.v_release\\) map\\(alloc:dt_always_from\.v_to\\) map\\(always,from:dt_always_from\.v_from\\) map\\(always,from:dt_always_from\.v_tofrom\\) map\\(alloc:dt_always_from\.v_always_alloc\\) map\\(alloc:dt_always_from\.v_always_release\\) map\\(alloc:dt_always_from\.v_always_to\\) map\\(always,from:dt_always_from\.v_always_from\\) map\\(always,from:dt_always_from\.v_always_tofrom\\) map\\(present,alloc:dt_always_from\.v_present_alloc\\) map\\(present,alloc:dt_always_from\.v_present_to\\) map\\(always,present,from:dt_always_from\.v_present_from\\) map\\(always,present,from:dt_always_from\.v_present_tofrom\\) map\\(present,alloc:dt_always_from\.v_always_present_alloc\\) map\\(present,alloc:dt_always_from\.v_always_present_to\\) map\\(always,present,from:dt_always_from\.v_always_present_from\\) map\\(always,present,from:dt_always_from\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(alloc:dt_always_tofrom\.v_alloc\\) map\\(alloc:dt_always_tofrom\.v_release\\) map\\(always,to:dt_always_tofrom\.v_to\\) map\\(always,from:dt_always_tofrom\.v_from\\) map\\(always,tofrom:dt_always_tofrom\.v_tofrom\\) map\\(alloc:dt_always_tofrom\.v_always_alloc\\) map\\(alloc:dt_always_tofrom\.v_always_release\\) map\\(always,to:dt_always_tofrom\.v_always_to\\) map\\(always,from:dt_always_tofrom\.v_always_from\\) map\\(always,tofrom:dt_always_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_always_tofrom\.v_present_alloc\\) map\\(always,present,to:dt_always_tofrom\.v_present_to\\) map\\(always,present,from:dt_always_tofrom\.v_present_from\\) map\\(always,present,tofrom:dt_always_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_always_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_always_tofrom\.v_always_present_to\\) map\\(always,present,from:dt_always_tofrom\.v_always_present_from\\) map\\(always,present,tofrom:dt_always_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_present_alloc\.v_alloc\\) map\\(present,alloc:dt_present_alloc\.v_release\\) map\\(present,alloc:dt_present_alloc\.v_to\\) map\\(present,alloc:dt_present_alloc\.v_from\\) map\\(present,alloc:dt_present_alloc\.v_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_always_alloc\\) map\\(present,alloc:dt_present_alloc\.v_always_release\\) map\\(present,alloc:dt_present_alloc\.v_always_to\\) map\\(present,alloc:dt_present_alloc\.v_always_from\\) map\\(present,alloc:dt_present_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_present_alloc\\) map\\(present,alloc:dt_present_alloc\.v_present_to\\) map\\(present,alloc:dt_present_alloc\.v_present_from\\) map\\(present,alloc:dt_present_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_present_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_present_alloc\.v_always_present_to\\) map\\(present,alloc:dt_present_alloc\.v_always_present_from\\) map\\(present,alloc:dt_present_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_present_to\.v_alloc\\) map\\(present,alloc:dt_present_to\.v_release\\) map\\(present,to:dt_present_to\.v_to\\) map\\(present,alloc:dt_present_to\.v_from\\) map\\(present,to:dt_present_to\.v_tofrom\\) map\\(present,alloc:dt_present_to\.v_always_alloc\\) map\\(present,alloc:dt_present_to\.v_always_release\\) map\\(always,present,to:dt_present_to\.v_always_to\\) map\\(present,alloc:dt_present_to\.v_always_from\\) map\\(always,present,to:dt_present_to\.v_always_tofrom\\) map\\(present,alloc:dt_present_to\.v_present_alloc\\) map\\(present,to:dt_present_to\.v_present_to\\) map\\(present,alloc:dt_present_to\.v_present_from\\) map\\(present,to:dt_present_to\.v_present_tofrom\\) map\\(present,alloc:dt_present_to\.v_always_present_alloc\\) map\\(always,present,to:dt_present_to\.v_always_present_to\\) map\\(present,alloc:dt_present_to\.v_always_present_from\\) map\\(always,present,to:dt_present_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_present_from\.v_alloc\\) map\\(present,alloc:dt_present_from\.v_release\\) map\\(present,alloc:dt_present_from\.v_to\\) map\\(present,from:dt_present_from\.v_from\\) map\\(present,from:dt_present_from\.v_tofrom\\) map\\(present,alloc:dt_present_from\.v_always_alloc\\) map\\(present,alloc:dt_present_from\.v_always_release\\) map\\(present,alloc:dt_present_from\.v_always_to\\) map\\(always,present,from:dt_present_from\.v_always_from\\) map\\(always,present,from:dt_present_from\.v_always_tofrom\\) map\\(present,alloc:dt_present_from\.v_present_alloc\\) map\\(present,alloc:dt_present_from\.v_present_to\\) map\\(present,from:dt_present_from\.v_present_from\\) map\\(present,from:dt_present_from\.v_present_tofrom\\) map\\(present,alloc:dt_present_from\.v_always_present_alloc\\) map\\(present,alloc:dt_present_from\.v_always_present_to\\) map\\(always,present,from:dt_present_from\.v_always_present_from\\) map\\(always,present,from:dt_present_from\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_present_tofrom\.v_alloc\\) map\\(present,alloc:dt_present_tofrom\.v_release\\) map\\(present,to:dt_present_tofrom\.v_to\\) map\\(present,from:dt_present_tofrom\.v_from\\) map\\(present,tofrom:dt_present_tofrom\.v_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_always_alloc\\) map\\(present,alloc:dt_present_tofrom\.v_always_release\\) map\\(always,present,to:dt_present_tofrom\.v_always_to\\) map\\(always,present,from:dt_present_tofrom\.v_always_from\\) map\\(always,present,tofrom:dt_present_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_present_alloc\\) map\\(present,to:dt_present_tofrom\.v_present_to\\) map\\(present,from:dt_present_tofrom\.v_present_from\\) map\\(present,tofrom:dt_present_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_present_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_present_tofrom\.v_always_present_to\\) map\\(always,present,from:dt_present_tofrom\.v_always_present_from\\) map\\(always,present,tofrom:dt_present_tofrom\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_always_present_alloc\.v_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_release\\) map\\(present,alloc:dt_always_present_alloc\.v_to\\) map\\(present,alloc:dt_always_present_alloc\.v_from\\) map\\(present,alloc:dt_always_present_alloc\.v_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_always_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_always_release\\) map\\(present,alloc:dt_always_present_alloc\.v_always_to\\) map\\(present,alloc:dt_always_present_alloc\.v_always_from\\) map\\(present,alloc:dt_always_present_alloc\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_present_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_present_to\\) map\\(present,alloc:dt_always_present_alloc\.v_present_from\\) map\\(present,alloc:dt_always_present_alloc\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_alloc\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_to\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_from\\) map\\(present,alloc:dt_always_present_alloc\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_always_present_to\.v_alloc\\) map\\(present,alloc:dt_always_present_to\.v_release\\) map\\(always,present,to:dt_always_present_to\.v_to\\) map\\(present,alloc:dt_always_present_to\.v_from\\) map\\(always,present,to:dt_always_present_to\.v_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_always_alloc\\) map\\(present,alloc:dt_always_present_to\.v_always_release\\) map\\(always,present,to:dt_always_present_to\.v_always_to\\) map\\(present,alloc:dt_always_present_to\.v_always_from\\) map\\(always,present,to:dt_always_present_to\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_present_alloc\\) map\\(always,present,to:dt_always_present_to\.v_present_to\\) map\\(present,alloc:dt_always_present_to\.v_present_from\\) map\\(always,present,to:dt_always_present_to\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_to\.v_always_present_alloc\\) map\\(always,present,to:dt_always_present_to\.v_always_present_to\\) map\\(present,alloc:dt_always_present_to\.v_always_present_from\\) map\\(always,present,to:dt_always_present_to\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_always_present_from\.v_alloc\\) map\\(present,alloc:dt_always_present_from\.v_release\\) map\\(present,alloc:dt_always_present_from\.v_to\\) map\\(always,present,from:dt_always_present_from\.v_from\\) map\\(always,present,from:dt_always_present_from\.v_tofrom\\) map\\(present,alloc:dt_always_present_from\.v_always_alloc\\) map\\(present,alloc:dt_always_present_from\.v_always_release\\) map\\(present,alloc:dt_always_present_from\.v_always_to\\) map\\(always,present,from:dt_always_present_from\.v_always_from\\) map\\(always,present,from:dt_always_present_from\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_from\.v_present_alloc\\) map\\(present,alloc:dt_always_present_from\.v_present_to\\) map\\(always,present,from:dt_always_present_from\.v_present_from\\) map\\(always,present,from:dt_always_present_from\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_from\.v_always_present_alloc\\) map\\(present,alloc:dt_always_present_from\.v_always_present_to\\) map\\(always,present,from:dt_always_present_from\.v_always_present_from\\) map\\(always,present,from:dt_always_present_from\.v_always_present_tofrom\\)" 1 "original" } }

! { dg-final { scan-tree-dump-times "#pragma omp target data map\\(present,alloc:dt_always_present_tofrom\.v_alloc\\) map\\(present,alloc:dt_always_present_tofrom\.v_release\\) map\\(always,present,to:dt_always_present_tofrom\.v_to\\) map\\(always,present,from:dt_always_present_tofrom\.v_from\\) map\\(always,present,tofrom:dt_always_present_tofrom\.v_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_alloc\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_release\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_to\\) map\\(always,present,from:dt_always_present_tofrom\.v_always_from\\) map\\(always,present,tofrom:dt_always_present_tofrom\.v_always_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_present_alloc\\) map\\(always,present,to:dt_always_present_tofrom\.v_present_to\\) map\\(always,present,from:dt_always_present_tofrom\.v_present_from\\) map\\(always,present,tofrom:dt_always_present_tofrom\.v_present_tofrom\\) map\\(present,alloc:dt_always_present_tofrom\.v_always_present_alloc\\) map\\(always,present,to:dt_always_present_tofrom\.v_always_present_to\\) map\\(always,present,from:dt_always_present_tofrom\.v_always_present_from\\) map\\(always,present,tofrom:dt_always_present_tofrom\.v_always_present_tofrom\\)" 1 "original" } }
