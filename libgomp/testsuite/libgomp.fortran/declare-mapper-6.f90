! { dg-do compile }  ! FIXME FIXME - set to 'run' once 'sorry' is fixed

! Runtime test for user-defined mapper instantiation on pointer and
! allocatable components (lastptrcomp), covering:
!   1. 1D pointer array with non-default lower bounds (standalone)
!   2. 1D pointer array inside a containing-struct mapper (target, re-associated
!      target on already-mapped struct, target enter/exit data, target data)
!   3. Allocatable array component (standalone target and enter/target/exit data
!      verifying an already-attached descriptor is not clobbered)
!   4. 2D pointer array component
!   5. Array pointer component with trailing non-pointer component truncation
!      and combined array + field offset bias
!   6. Non-pointer prefix component before pointer array component
!   7. Scalar pointer & allocatable components: trailing non-pointer component
!      with non-zero bias, inner-mapper modifier isolation ('always' on inner
!      clause not leaking to outer pointer), map-kind compatibility ('from',
!      'alloc', 'present'), and whole-pointee inner mapper ('ref_ptr' vs
!      pointee duplicate-clause separation).

program test_declare_mapper_lastptrcomp
  implicit none

  type inner_t
    integer :: sub
    integer :: val
  end type inner_t

  type mid_t
    integer :: pad
    type(inner_t) :: elem
  end type mid_t

  type nest_t
    integer :: ntag
    type(inner_t), pointer :: arr(:) => null()
  end type nest_t

  type outer_ptr_t
    integer :: tag
    type(inner_t), pointer :: ptr => null()
    type(inner_t), pointer :: arr(:) => null()
    type(inner_t), pointer :: arr2d(:,:) => null()
    type(mid_t), pointer :: mptr => null()
    type(mid_t), pointer :: marr(:) => null()
    type(nest_t) :: nest
  end type outer_ptr_t

  type outer_alloc_t
    integer :: tag
    type(inner_t), allocatable :: aptr
    type(inner_t), allocatable :: aarr(:)
  end type outer_alloc_t

  !$omp declare mapper(inner: inner_t :: v) map(tofrom: v%sub, v%val)
  !$omp declare mapper(inner_always: inner_t :: v) &
  !$omp   map(always, tofrom: v%sub) map(tofrom: v%val)
  !$omp declare mapper(inner_whole: inner_t :: v) map(tofrom: v)

  !$omp declare mapper(my_ptr: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%ptr)
  !$omp declare mapper(my_arr: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%arr(2))
  !$omp declare mapper(my_marr: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%marr(2)%elem)
  !$omp declare mapper(my_mptr: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%mptr%elem)
  !$omp declare mapper(my_iso: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner_always), tofrom: v%ptr)
  !$omp declare mapper(my_alloc_outer: outer_ptr_t :: v) &
  !$omp   map(alloc: v) map(mapper(inner), tofrom: v%ptr)
  !$omp declare mapper(my_whole: outer_ptr_t :: v) &
  !$omp   map(v) map(mapper(inner_whole), tofrom: v%ptr)

  type(outer_ptr_t) :: p
  type(outer_alloc_t) :: pa
  type(inner_t), target :: tgt_s, tgt_s2
  type(inner_t), target :: tgt_arr_lb(-1:2)
  type(inner_t), target :: tgt_arr_a(4), tgt_arr_b(4)
  type(inner_t), target :: tgt_arr2d(3, 4)
  type(mid_t), target :: tgt_m, tgt_marr(3)
  integer :: i, j, err

  ! ------------------------------------------------------------------
  ! Test 1: Standalone 1D pointer array with non-default lower bound
  !         (-1:2), mapping non-first element p%arr(1) via mapper.
  ! ------------------------------------------------------------------
  do i = -1, 2
    tgt_arr_lb(i)%sub = 100 + i
    tgt_arr_lb(i)%val = 200 + i
  end do
  p%arr => tgt_arr_lb
  err = 0

  !$omp target map(mapper(inner), tofrom: p%arr(1)) map(tofrom: err)
    if (.not. associated(p%arr)) then
      err = 1
    else if (lbound(p%arr, 1) /= -1 .or. ubound(p%arr, 1) /= 2) then
      err = 2
    else if (p%arr(1)%sub /= 101 .or. p%arr(1)%val /= 201) then
      err = 3
    else
      p%arr(1)%sub = 1010
      p%arr(1)%val = 2010
    end if
  !$omp end target

  if (err /= 0) stop 1
  if (tgt_arr_lb(1)%sub /= 1010 .or. tgt_arr_lb(1)%val /= 2010) stop 2
  if (tgt_arr_lb(-1)%sub /= 99 .or. tgt_arr_lb(0)%sub /= 100 &
      .or. tgt_arr_lb(2)%sub /= 102) stop 3
  p%arr => null()

  ! ------------------------------------------------------------------
  ! Test 2: 1D pointer array inside a containing-struct mapper:
  !         (a) fresh target, (b) re-associated target on already-mapped
  !         struct, (c) target enter data + bare target + inner target
  !         + target exit data, (d) target data + bare target.
  ! ------------------------------------------------------------------
  do i = 1, 4
    tgt_arr_a(i)%sub = 10 * i
    tgt_arr_a(i)%val = 10 * i + 1
    tgt_arr_b(i)%sub = 100 * i
    tgt_arr_b(i)%val = 100 * i + 1
  end do

  ! 2a: Fresh target with my_arr
  p%tag = 21
  p%arr => tgt_arr_a
  err = 0

  !$omp target map(mapper(my_arr), tofrom: p) map(tofrom: err)
    if (p%tag /= 21 .or. .not. associated(p%arr)) then
      err = 1
    else if (p%arr(2)%sub /= 20 .or. p%arr(2)%val /= 21) then
      err = 2
    else
      p%arr(2)%sub = 220
      p%arr(2)%val = 221
    end if
  !$omp end target

  if (err /= 0) stop 4
  if (tgt_arr_a(2)%sub /= 220 .or. tgt_arr_a(2)%val /= 221) stop 5
  if (tgt_arr_a(1)%sub /= 10 .or. tgt_arr_a(3)%sub /= 30) stop 6

  ! 2b: 'p' already mapped with p%arr => tgt_arr_a, then re-associated
  !     to unmapped tgt_arr_b of the same shape.
  tgt_arr_a(2)%sub = 20
  tgt_arr_a(2)%val = 21
  p%tag = 22
  p%arr => tgt_arr_a

  !$omp target enter data map(to: p)

  p%arr => tgt_arr_b
  err = 0

  !$omp target map(mapper(my_arr), tofrom: p) map(tofrom: err)
    if (.not. associated(p%arr)) then
      err = 1
    else if (p%arr(2)%sub /= 200 .or. p%arr(2)%val /= 201) then
      err = 2
    else
      p%arr(2)%sub = 2200
      p%arr(2)%val = 2201
    end if
  !$omp end target

  if (err /= 0) stop 7
  if (tgt_arr_b(2)%sub /= 2200 .or. tgt_arr_b(2)%val /= 2201) stop 8
  if (tgt_arr_a(2)%sub /= 20 .or. tgt_arr_a(2)%val /= 21) stop 9

  !$omp target exit data map(delete: p)

  ! 2c: target enter data + bare target + inner target + target exit data
  p%tag = 23
  tgt_arr_a(2)%sub = 30
  tgt_arr_a(2)%val = 31
  p%arr => tgt_arr_a
  err = 0

  !$omp target enter data map(mapper(my_arr), to: p)

  !$omp target map(tofrom: err)
    if (p%tag /= 23 .or. .not. associated(p%arr)) then
      err = 1
    else if (p%arr(2)%sub /= 30 .or. p%arr(2)%val /= 31) then
      err = 2
    else
      p%arr(2)%val = 310
    end if
  !$omp end target
  if (err /= 0) stop 10

  !$omp target map(tofrom: p%arr(2)%sub) map(tofrom: err)
    if (.not. associated(p%arr)) then
      err = 1
    else if (p%arr(2)%sub /= 30) then
      err = 2
    else
      p%arr(2)%sub = 300
    end if
  !$omp end target
  if (err /= 0) stop 11

  !$omp target exit data map(mapper(my_arr), from: p)

  if (tgt_arr_a(2)%sub /= 300 .or. tgt_arr_a(2)%val /= 310) stop 12

  ! 2d: target data + bare target
  p%tag = 24
  tgt_arr_a(2)%sub = 40
  tgt_arr_a(2)%val = 41
  err = 0

  !$omp target data map(mapper(my_arr), tofrom: p)
    !$omp target map(tofrom: err)
      if (p%tag /= 24 .or. .not. associated(p%arr)) then
        err = 1
      else if (p%arr(2)%sub /= 40 .or. p%arr(2)%val /= 41) then
        err = 2
      else
        p%arr(2)%sub = 400
        p%arr(2)%val = 410
      end if
    !$omp end target
  !$omp end target data

  if (err /= 0) stop 13
  if (tgt_arr_a(2)%sub /= 400 .or. tgt_arr_a(2)%val /= 410) stop 14
  p%arr => null()

  ! ------------------------------------------------------------------
  ! Test 3: Allocatable array component as lastptrcomp:
  !         standalone target, plus enter/target/exit data to ensure an
  !         already-attached array descriptor is not clobbered.
  ! ------------------------------------------------------------------
  allocate(pa%aarr(4))
  do i = 1, 4
    pa%aarr(i)%sub = 50 + i
    pa%aarr(i)%val = 60 + i
  end do
  err = 0

  !$omp target map(mapper(inner), tofrom: pa%aarr(3)) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }
    if (.not. allocated(pa%aarr)) then
      err = 1
    else if (size(pa%aarr) /= 4) then
      err = 2
    else if (pa%aarr(3)%sub /= 53 .or. pa%aarr(3)%val /= 63) then
      err = 3
    else
      pa%aarr(3)%sub = 530
      pa%aarr(3)%val = 630
    end if
  !$omp end target

  if (err /= 0) stop 15
  if (pa%aarr(3)%sub /= 530 .or. pa%aarr(3)%val /= 630) stop 16
  if (pa%aarr(1)%sub /= 51 .or. pa%aarr(2)%sub /= 52 &
      .or. pa%aarr(4)%sub /= 54) stop 17

  ! Re-entering via mapper when already mapped & attached by enter data
  pa%aarr(3)%sub = 55
  pa%aarr(3)%val = 65
  err = 0

  !$omp target enter data map(mapper(inner), to: pa%aarr(3))  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }

  !$omp target map(mapper(inner), tofrom: pa%aarr(3)) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }

    if (.not. allocated(pa%aarr)) then
      err = 1
    else if (pa%aarr(3)%sub /= 55 .or. pa%aarr(3)%val /= 65) then
      err = 2
    else
      pa%aarr(3)%sub = 550
      pa%aarr(3)%val = 650
    end if
  !$omp end target

  if (err /= 0) stop 18

  !$omp target exit data map(mapper(inner), from: pa%aarr(3))  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }

  if (pa%aarr(3)%sub /= 550 .or. pa%aarr(3)%val /= 650) stop 19
  deallocate(pa%aarr)

  ! ------------------------------------------------------------------
  ! Test 4: 2D pointer array component as lastptrcomp.
  ! ------------------------------------------------------------------
  do j = 1, 4
    do i = 1, 3
      tgt_arr2d(i, j)%sub = i * 10 + j
      tgt_arr2d(i, j)%val = i * 100 + j
    end do
  end do
  p%arr2d => tgt_arr2d
  err = 0

  !$omp target map(mapper(inner), tofrom: p%arr2d(2, 3)) map(tofrom: err)
    if (.not. associated(p%arr2d)) then
      err = 1
    else if (size(p%arr2d, 1) /= 3 .or. size(p%arr2d, 2) /= 4) then
      err = 2
    else if (p%arr2d(2, 3)%sub /= 23 .or. p%arr2d(2, 3)%val /= 203) then
      err = 3
    else
      p%arr2d(2, 3)%sub = 230
      p%arr2d(2, 3)%val = 2030
    end if
  !$omp end target

  if (err /= 0) stop 20
  if (tgt_arr2d(2, 3)%sub /= 230 .or. tgt_arr2d(2, 3)%val /= 2030) stop 21
  if (tgt_arr2d(1, 1)%sub /= 11 .or. tgt_arr2d(3, 4)%sub /= 34) stop 22
  p%arr2d => null()

  ! ------------------------------------------------------------------
  ! Test 5: Array pointer component with trailing non-pointer component
  !         truncation (p%marr(2)%elem -> p%marr) and combined array +
  !         field offset bias.
  ! ------------------------------------------------------------------
  do i = 1, 3
    tgt_marr(i)%pad = -i
    tgt_marr(i)%elem%sub = 70 + i
    tgt_marr(i)%elem%val = 80 + i
  end do
  p%marr => tgt_marr
  err = 0

  !$omp target map(mapper(inner), tofrom: p%marr(2)%elem) map(tofrom: err)
    if (.not. associated(p%marr)) then
      err = 1
    else if (p%marr(2)%elem%sub /= 72 .or. p%marr(2)%elem%val /= 82) then
      err = 2
    else
      p%marr(2)%elem%sub = 720
      p%marr(2)%elem%val = 820
    end if
  !$omp end target

  if (err /= 0) stop 23
  if (tgt_marr(2)%elem%sub /= 720 .or. tgt_marr(2)%elem%val /= 820) stop 24
  if (tgt_marr(2)%pad /= -2 .or. tgt_marr(1)%elem%sub /= 71) stop 25

  ! Same via containing-struct mapper my_marr
  p%tag = 51
  tgt_marr(2)%elem%sub = 75
  tgt_marr(2)%elem%val = 85
  err = 0

  !$omp target map(mapper(my_marr), tofrom: p) map(tofrom: err)
    if (p%tag /= 51 .or. .not. associated(p%marr)) then
      err = 1
    else if (p%marr(2)%elem%sub /= 75 .or. p%marr(2)%elem%val /= 85) then
      err = 2
    else
      p%marr(2)%elem%sub = 750
      p%marr(2)%elem%val = 850
    end if
  !$omp end target

  if (err /= 0) stop 26
  if (tgt_marr(2)%elem%sub /= 750 .or. tgt_marr(2)%elem%val /= 850) stop 27
  p%marr => null()

  ! ------------------------------------------------------------------
  ! Test 6: Non-pointer prefix component before pointer array component
  !         (p%nest%arr(2) -> p%nest%arr).
  ! ------------------------------------------------------------------
  do i = 1, 4
    tgt_arr_a(i)%sub = 90 + i
    tgt_arr_a(i)%val = 95 + i
  end do
  p%nest%ntag = 61
  p%nest%arr => tgt_arr_a
  err = 0

  !$omp target map(mapper(inner), tofrom: p%nest%arr(2)) map(tofrom: err)
    if (.not. associated(p%nest%arr)) then
      err = 1
    else if (p%nest%arr(2)%sub /= 92 .or. p%nest%arr(2)%val /= 97) then
      err = 2
    else
      p%nest%arr(2)%sub = 920
      p%nest%arr(2)%val = 970
    end if
  !$omp end target

  if (err /= 0) stop 28
  if (tgt_arr_a(2)%sub /= 920 .or. tgt_arr_a(2)%val /= 970) stop 29
  p%nest%arr => null()

  ! ------------------------------------------------------------------
  ! Test 7: Scalar pointer & allocatable lastptrcomp coverage:
  !   7a. Scalar pointer with trailing non-pointer component & non-zero
  !       bias (p%mptr%elem), standalone and with containing struct.
  !   7b. Scalar allocatable component (pa%aptr).
  !   7c. Inner-mapper modifier isolation ('always' on inner clause).
  !   7d. Map-kind compatibility ('from', 'alloc', 'present').
  !   7e. Whole-pointee inner mapper ('ref_ptr' vs pointee separation).
  ! ------------------------------------------------------------------

  ! 7a: p%mptr%elem (bias = offsetof(mid_t, elem) = 4)
  tgt_m%pad = -9
  tgt_m%elem%sub = 11
  tgt_m%elem%val = 12
  p%mptr => tgt_m
  err = 0

  !$omp target map(mapper(inner), tofrom: p%mptr%elem) map(tofrom: err)
    if (.not. associated(p%mptr)) then
      err = 1
    else if (p%mptr%elem%sub /= 11 .or. p%mptr%elem%val /= 12) then
      err = 2
    else
      p%mptr%elem%sub = 111
      p%mptr%elem%val = 112
    end if
  !$omp end target

  if (err /= 0) stop 30
  if (tgt_m%elem%sub /= 111 .or. tgt_m%elem%val /= 112) stop 31

  p%tag = 71
  tgt_m%elem%sub = 13
  tgt_m%elem%val = 14
  err = 0

  !$omp target enter data map(mapper(my_mptr), to: p)

  !$omp target map(tofrom: err)
    if (p%tag /= 71 .or. .not. associated(p%mptr)) then
      err = 1
    else if (p%mptr%elem%sub /= 13 .or. p%mptr%elem%val /= 14) then
      err = 2
    else
      p%mptr%elem%sub = 130
      p%mptr%elem%val = 140
    end if
  !$omp end target
  if (err /= 0) stop 32

  !$omp target exit data map(mapper(my_mptr), from: p)

  if (tgt_m%elem%sub /= 130 .or. tgt_m%elem%val /= 140) stop 33
  p%mptr => null()

  ! 7b: Scalar allocatable component pa%aptr
  allocate(pa%aptr)
  pa%aptr%sub = 15
  pa%aptr%val = 16
  err = 0

  !$omp target map(mapper(inner), tofrom: pa%aptr) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(inner_t\\)'" }
    if (.not. allocated(pa%aptr)) then
      err = 1
    else if (pa%aptr%sub /= 15 .or. pa%aptr%val /= 16) then
      err = 2
    else
      pa%aptr%sub = 150
      pa%aptr%val = 160
    end if
  !$omp end target

  if (err /= 0) stop 34
  if (pa%aptr%sub /= 150 .or. pa%aptr%val /= 160) stop 35
  deallocate(pa%aptr)

  ! 7c: Inner-mapper modifier isolation ('always' on inner v%sub must not
  !     leak onto p%ptr and fail compatibility with map(tofrom: p))
  p%tag = 73
  tgt_s%sub = 17
  tgt_s%val = 18
  p%ptr => tgt_s
  err = 0

  !$omp target map(mapper(my_iso), tofrom: p) map(tofrom: err)
    if (p%tag /= 73 .or. .not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 17 .or. p%ptr%val /= 18) then
      err = 2
    else
      p%ptr%sub = 170
      p%ptr%val = 180
    end if
  !$omp end target

  if (err /= 0) stop 36
  if (tgt_s%sub /= 170 .or. tgt_s%val /= 180) stop 37

  ! 7d: Map-kind compatibility: 'from', 'alloc' outer, and 'present'
  p%tag = 0
  tgt_s%sub = 0
  tgt_s%val = 0
  p%ptr => tgt_s
  err = 0

  !$omp target map(mapper(my_ptr), from: p) map(tofrom: err)  ! { dg-bogus "data movement for component 'p.ptr' is not compatible with movement for struct 'p'" "" { xfail *-*-* } }
    if (.not. associated(p%ptr)) then
      err = 1
    else
      p%tag = 74
      p%ptr%sub = 190
      p%ptr%val = 200
    end if
  !$omp end target

  if (err /= 0) stop 38
  if (p%tag /= 74 .or. tgt_s%sub /= 190 .or. tgt_s%val /= 200) stop 39
  if (.not. associated(p%ptr, tgt_s)) stop 40

  tgt_s%sub = 21
  tgt_s%val = 22
  err = 0

  !$omp target map(mapper(my_alloc_outer), tofrom: p) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 21 .or. p%ptr%val /= 22) then
      err = 2
    else
      p%ptr%sub = 210
      p%ptr%val = 220
    end if
  !$omp end target

  if (err /= 0) stop 41
  if (tgt_s%sub /= 210 .or. tgt_s%val /= 220) stop 42

  ! Same 'alloc' outer struct mapper on target enter/exit data (verifies
  ! attach(p.ptr) is ordered after alloc(p) on target enter data).
  tgt_s%sub = 215
  tgt_s%val = 225
  err = 0

  !$omp target enter data map(mapper(my_alloc_outer), to: p)

  !$omp target map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 215 .or. p%ptr%val /= 225) then
      err = 2
    else
      p%ptr%sub = 2150
      p%ptr%val = 2250
    end if
  !$omp end target
  if (err /= 0) stop 49

  !$omp target exit data map(mapper(my_alloc_outer), from: p)

  if (tgt_s%sub /= 2150 .or. tgt_s%val /= 2250) stop 50

  p%tag = 75
  tgt_s%sub = 23
  tgt_s%val = 24
  err = 0

  !$omp target enter data map(mapper(my_ptr), to: p)

  !$omp target map(mapper(my_ptr), present, tofrom: p) map(tofrom: err)  ! { dg-bogus "data movement for component 'p.ptr' is not compatible with movement for struct 'p'" "" { xfail *-*-* } }
    if (p%tag /= 75 .or. .not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 23 .or. p%ptr%val /= 24) then
      err = 2
    else
      p%ptr%sub = 230
      p%ptr%val = 240
    end if
  !$omp end target
  if (err /= 0) stop 43

  !$omp target exit data map(mapper(my_ptr), from: p)

  if (tgt_s%sub /= 230 .or. tgt_s%val /= 240) stop 44

  ! 7e: Whole-pointee inner mapper (inner_whole maps 'v', not components)
  !     both standalone and inside my_whole.
  tgt_s2%sub = 25
  tgt_s2%val = 26
  p%ptr => tgt_s2
  err = 0

  !$omp target map(mapper(inner_whole), tofrom: p%ptr) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 25 .or. p%ptr%val /= 26) then
      err = 2
    else
      p%ptr%sub = 250
      p%ptr%val = 260
    end if
  !$omp end target

  if (err /= 0) stop 45
  if (tgt_s2%sub /= 250 .or. tgt_s2%val /= 260) stop 46

  p%tag = 76
  tgt_s2%sub = 27
  tgt_s2%val = 28
  err = 0

  !$omp target map(mapper(my_whole), tofrom: p) map(tofrom: err)
    if (p%tag /= 76 .or. .not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 27 .or. p%ptr%val /= 28) then
      err = 2
    else
      p%ptr%sub = 270
      p%ptr%val = 280
    end if
  !$omp end target

  if (err /= 0) stop 47
  if (tgt_s2%sub /= 270 .or. tgt_s2%val /= 280) stop 48
  p%ptr => null()

end program test_declare_mapper_lastptrcomp
