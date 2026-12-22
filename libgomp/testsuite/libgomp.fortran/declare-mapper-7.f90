! Check scalar pointers with pointer attachment
program test_declare_mapper_attach
  implicit none

  type t2
    integer :: sub
    integer :: val
  end type t2

  type t
    integer :: tag
    type(t2), pointer :: ptr => null()
  end type t

  !$omp declare mapper(inner: t2 :: v) map(tofrom: v%sub, v%val)
  !$omp declare mapper(my: t :: v) map(v) map(mapper(inner), tofrom: v%ptr)

  type(t) :: p
  type(t2), target :: tgt1, tgt2, tgt3
  integer :: err

  ! ------------------------------------------------------------------
  ! Test 1: 'p' is already mapped (with p%ptr => null()), then p%ptr
  !         is associated to an unmapped target, and mapped using
  !         declare mapper 'my' (no 'attach', no ref_ptr/ref_ptee).
  !         Pointer attachment for p%ptr must be updated on entry
  !         because the pointee is newly created in the device data env.
  ! ------------------------------------------------------------------
  p%tag = 1
  p%ptr => null()
  tgt1%sub = 11
  tgt1%val = 22

  !$omp target enter data map(to: p)

  p%ptr => tgt1
  err = 0

  !$omp target map(mapper(my), tofrom: p) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 11 .or. p%ptr%val /= 22) then
      err = 2
    else
      p%ptr%sub = 110
      p%ptr%val = 220
    end if
  !$omp end target

  if (err /= 0) stop 1
  if (tgt1%sub /= 110 .or. tgt1%val /= 220) stop 2
  if (p%ptr%sub /= 110 .or. p%ptr%val /= 220) stop 3

  !$omp target exit data map(delete: p)
  p%ptr => null()

  ! ------------------------------------------------------------------
  ! Test 2: 'p' is already mapped (with p%ptr => null()), then p%ptr
  !         is associated to an unmapped target, and only p%ptr%sub
  !         is explicitly mapped via '!$omp target map(p%ptr%sub)'.
  ! ------------------------------------------------------------------
  p%tag = 2
  p%ptr => null()
  tgt2%sub = 33
  tgt2%val = 44

  !$omp target enter data map(to: p)

  p%ptr => tgt2
  err = 0

  !$omp target map(tofrom: p%ptr%sub) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 33) then
      err = 2
    else
      p%ptr%sub = 330
    end if
  !$omp end target

  if (err /= 0) stop 4
  if (tgt2%sub /= 330) stop 5
  if (p%ptr%sub /= 330) stop 6
  if (tgt2%val /= 44) stop 7

  !$omp target exit data map(delete: p)
  p%ptr => null()

  ! ------------------------------------------------------------------
  ! Test 3: 'p' is already present WITH p%ptr mapped via declare mapper
  !         'my', and an inner target region uses '!$omp target
  !         map(p%ptr%sub)'.
  ! ------------------------------------------------------------------
  p%tag = 3
  tgt3%sub = 55
  tgt3%val = 66
  p%ptr => tgt3
  err = 0

  !$omp target enter data map(mapper(my), to: p)

  ! Verify that target enter data itself attached p%ptr (without re-mapping
  ! p%ptr%sub on the target construct).
  !$omp target map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 55 .or. p%ptr%val /= 66) then
      err = 2
    end if
  !$omp end target

  if (err /= 0) stop 11

  !$omp target map(tofrom: p%ptr%sub) map(tofrom: err)
    if (.not. associated(p%ptr)) then
      err = 1
    else if (p%ptr%sub /= 55) then
      err = 2
    else
      p%ptr%sub = 550
    end if
  !$omp end target

  if (err /= 0) stop 8

  !$omp target exit data map(mapper(my), from: p)

  if (tgt3%sub /= 550 .or. tgt3%val /= 66) stop 9
  if (p%ptr%sub /= 550) stop 10

  print *, "PASS"
end program test_declare_mapper_attach
