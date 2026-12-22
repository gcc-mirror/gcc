! As declare-mapper-7.f90 - but check ARRAY pointers
program test_declare_mapper_attach
  implicit none

  type t2
    integer :: sub
    integer :: val
  end type t2

  type t
    integer :: tag(2)
    type(t2), pointer :: ptr(:) => null()
  end type t

  !$omp declare mapper(inner: t2 :: v) map(tofrom: v%sub, v%val)
  !$omp declare mapper(my: t :: v) map(v) map(mapper(inner), tofrom: v%ptr(1))

  type(t) :: p
  type(t2), target :: tgt1(2), tgt2(1), tgt3(-1:2)
  integer :: err

  ! ------------------------------------------------------------------
  ! Test 1: 'p' is already mapped (with p%ptr => null()), then p%ptr
  !         is associated to an unmapped target, and mapped using
  !         declare mapper 'my' (no 'attach', no ref_ptr/ref_ptee).
  !         Pointer attachment for p%ptr must be updated on entry
  !         because the pointee is newly created in the device data env.
  ! ------------------------------------------------------------------
  p%tag = [1,2]
  p%ptr => null()
  tgt1(1)%sub = 11
  tgt1(1)%val = 22

  !$omp target enter data map(to: p)

  p%ptr => tgt1
  err = 0

  !$omp target map(mapper(my), tofrom: p) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr(1)%sub /= 11 .or. p%ptr(1)%val /= 22) then
      err = 2
    else
      p%ptr(1)%sub = 110
      p%ptr(1)%val = 220
    end if
  !$omp end target

  if (err /= 0) stop 1
  if (tgt1(1)%sub /= 110 .or. tgt1(1)%val /= 220) stop 2
  if (p%ptr(1)%sub /= 110 .or. p%ptr(1)%val /= 220) stop 3

  !$omp target exit data map(delete: p)
  p%ptr => null()

  ! ------------------------------------------------------------------
  ! Test 2: 'p' is already mapped (with p%ptr => null()), then p%ptr
  !         is associated to an unmapped target, and only p%ptr%sub
  !         is explicitly mapped via '!$omp target map(p%ptr%sub)'.
  ! ------------------------------------------------------------------
  p%tag = 2
  p%ptr => null()
  tgt2(1)%sub = 33
  tgt2(1)%val = 44

  !$omp target enter data map(to: p)

  p%ptr => tgt2
  err = 0

  !$omp target map(tofrom: p%ptr(1)%sub) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr(1)%sub /= 33) then
      err = 2
    else
      p%ptr(1)%sub = 330
    end if
  !$omp end target

  if (err /= 0) stop 4
  if (tgt2(1)%sub /= 330) stop 5
  if (p%ptr(1)%sub /= 330) stop 6
  if (tgt2(1)%val /= 44) stop 7

  !$omp target exit data map(delete: p)
  p%ptr => null()

  ! ------------------------------------------------------------------
  ! Test 3: 'p' is already present WITH p%ptr mapped via declare mapper
  !         'my', and an inner target region uses '!$omp target
  !         map(p%ptr%sub)'.
  ! ------------------------------------------------------------------
  tgt3(:)%sub = 99
  tgt3(:)%val = 99
  p%tag = 3
  p%ptr => tgt3
  tgt3(1)%sub = 55
  tgt3(1)%val = 66
  err = 0

  !$omp target enter data map(mapper(my), to: p)

  ! Verify that target enter data itself attached p%ptr (without re-mapping
  ! p%ptr%sub on the target construct).
  !$omp target map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr(1)%sub /= 55 .or. p%ptr(1)%val /= 66) then
      err = 2
    end if
  !$omp end target

  if (err /= 0) stop 11

  !$omp target map(tofrom: p%ptr(1)%sub) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr(1)%sub /= 55) then
      err = 2
    else
      p%ptr(1)%sub = 550
    end if
  !$omp end target

  if (err /= 0) stop 8

  !$omp target exit data map(mapper(my), from: p)

  if (tgt3(1)%sub /= 550 .or. tgt3(1)%val /= 66) stop 9
  if (p%ptr(1)%sub /= 550) stop 10

  print *, "PASS"
end program test_declare_mapper_attach
