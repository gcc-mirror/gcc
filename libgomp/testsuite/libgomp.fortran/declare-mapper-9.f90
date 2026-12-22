! { dg-do compile }  ! FIXME FIXME - set to 'run' once 'sorry' is fixed

! As declare-mapper-7.f90 - but check SCALAR COARRAYS - needs to be
! allocatables as coarray pointers are not permitted.

! { dg-additional-options "-fcoarray=single" }

program test_declare_mapper_attach
  implicit none

  type t2
    integer :: sub
    integer :: val
  end type t2

  type t
    integer :: tag
    type(t2), allocatable :: alloc[:]
  end type t

  !$omp declare mapper(inner: t2 :: v) map(tofrom: v%sub, v%val)
  !$omp declare mapper(my: t :: v) map(v) map(mapper(inner), tofrom: v%alloc)

  type(t) :: p
  type(t2) :: tgt1, tgt2, tgt3
  integer :: err

  ! ------------------------------------------------------------------
  ! Test 1: 'p' is already mapped (with p%alloc unallocated), then p%alloc
  !         is allocated (data is unmapped), and mapped using
  !         declare mapper 'my' (no 'attach', no ref_ptr/ref_ptee).
  !         Pointer attachment for p%alloc must be updated on entry
  !         because the pointee is newly created in the device data env.
  ! ------------------------------------------------------------------
  p%tag = 1
  tgt1%sub = 11
  tgt1%val = 22

  !$omp target enter data map(to: p)

  allocate(p%alloc[*], source = tgt1)
  err = 0

  !$omp target map(mapper(my), tofrom: p) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated(p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 11 .or. p%alloc%val /= 22) then
      err = 2
    else
      p%alloc%sub = 110
      p%alloc%val = 220
    end if
  !$omp end target

  if (err /= 0) stop 1
  if (p%alloc%sub /= 110 .or. p%alloc%val /= 220) stop 3

  !$omp target exit data map(delete: p)
  deallocate(p%alloc)

  ! ------------------------------------------------------------------
  ! Test 2: 'p' is already mapped (with p%alloc unallocated), then p%alloc
  !         is allocated (data is unmapped), and only p%alloc%sub
  !         is explicitly mapped via '!$omp target map(p%alloc%sub)'.
  ! ------------------------------------------------------------------
  p%tag = 2
  tgt2%sub = 33
  tgt2%val = 44

  !$omp target enter data map(to: p)

  allocate (p%alloc[*], source = tgt2)
  err = 0

  !$omp target map(tofrom: p%alloc%sub) map(tofrom: err)
    if (.not. allocated(p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 33) then
      err = 2
    else
      p%alloc%sub = 330
    end if
  !$omp end target

  if (err /= 0) stop 4
  if (p%alloc%sub /= 330) stop 6
  if (p%alloc%val /= 44) stop 7

  !$omp target exit data map(delete: p)
  deallocate(p%alloc)

  ! ------------------------------------------------------------------
  ! Test 3: 'p' is already present WITH p%alloc mapped via declare mapper
  !         'my', and an inner target region uses '!$omp target
  !         map(p%alloc%sub)'.
  ! ------------------------------------------------------------------
  p%tag = 3
  tgt3%sub = 55
  tgt3%val = 66
  allocate (p%alloc[*], source = tgt3)
  err = 0

  !$omp target enter data map(mapper(my), to: p)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }

  ! Verify that target enter data itself attached p%alloc (without re-mapping
  ! p%alloc%sub on the target construct).
  !$omp target map(tofrom: err)
    if (.not. allocated(p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 55 .or. p%alloc%val /= 66) then
      err = 2
    end if
  !$omp end target

  if (err /= 0) stop 11

  !$omp target map(tofrom: p%alloc%sub) map(tofrom: err)
    if (.not. allocated(p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 55) then
      err = 2
    else
      p%alloc%sub = 550
    end if
  !$omp end target

  if (err /= 0) stop 8

  !$omp target exit data map(mapper(my), from: p)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }

  if (p%alloc%sub /= 550 .or. p%alloc%val /= 66) stop 9

  print *, "PASS"
end program test_declare_mapper_attach
