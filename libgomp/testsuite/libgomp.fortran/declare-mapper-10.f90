! { dg-do compile }  ! FIXME FIXME - set to 'run' once 'sorry' is fixed
! { dg-additional-options "-fcoarray=single" }
!
! Test declare mapper with allocatable components (coarray and non-coarray)
! where the mapper maps both the containing struct and subcomponents of an
! allocatable component via an inner mapper.  Deep mapping of the containing
! struct must not emit a duplicate whole-component mapping for an allocatable
! component that is already explicitly mapped on the same construct.

module declare_mapper_10_mod
  implicit none

  type t2
    integer :: sub
    integer :: val
  end type t2

  type t_co
    integer :: tag
    type(t2), allocatable :: alloc[:]
  end type t_co

  type t_sc
    integer :: tag
    type(t2), allocatable :: salloc
  end type t_sc

  type t_two
    integer :: tag
    type(t2), allocatable :: mapped_co[:]
    type(t2), allocatable :: deep_co[:]
    type(t2), allocatable :: mapped_sc
    type(t2), allocatable :: deep_sc
  end type t_two

  !$omp declare mapper(inner: t2 :: v) map(tofrom: v%sub, v%val)
  !$omp declare mapper(inner_sub: t2 :: v) map(tofrom: v%sub)

  !$omp declare mapper(my_co: t_co :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%alloc)
  !$omp declare mapper(my_co_sub: t_co :: v) &
  !$omp   map(v) map(mapper(inner_sub), tofrom: v%alloc)

  !$omp declare mapper(my_sc: t_sc :: v) &
  !$omp   map(v) map(mapper(inner), tofrom: v%salloc)

  !$omp declare mapper(my_two: t_two :: v) &
  !$omp   map(v) &
  !$omp   map(mapper(inner), tofrom: v%mapped_co) &
  !$omp   map(mapper(inner), tofrom: v%mapped_sc)

contains

  subroutine test_dummy_co (p)
    type(t_co), intent(inout) :: p
    integer :: err

    err = 0
    !$omp target map(mapper(my_co), tofrom: p) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
      if (.not. allocated (p%alloc)) then
        err = 1
      else if (p%alloc%sub /= 71 .or. p%alloc%val /= 72) then
        err = 2
      else
        p%alloc%sub = 710
        p%alloc%val = 720
      end if
    !$omp end target
    if (err /= 0) stop 30
    if (p%alloc%sub /= 710 .or. p%alloc%val /= 720) stop 31
  end subroutine test_dummy_co

  subroutine test_dummy_sc (p)
    type(t_sc), intent(inout) :: p
    integer :: err

    err = 0
    !$omp target map(mapper(my_sc), tofrom: p) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
      if (.not. allocated (p%salloc)) then
        err = 1
      else if (p%salloc%sub /= 81 .or. p%salloc%val /= 82) then
        err = 2
      else
        p%salloc%sub = 810
        p%salloc%val = 820
      end if
    !$omp end target
    if (err /= 0) stop 32
    if (p%salloc%sub /= 810 .or. p%salloc%val /= 820) stop 33
  end subroutine test_dummy_sc

end module declare_mapper_10_mod

program test_declare_mapper_alloc_overlap
  use declare_mapper_10_mod
  implicit none

  type(t_co) :: p
  type(t_sc) :: ps
  type(t_two) :: pt
  type(t2) :: tgt
  integer :: err

  ! ------------------------------------------------------------------
  ! Case 1: Coarray allocatable component: mapped unallocated, then
  !         allocated on host, then mapped via declare mapper 'my_co'.
  ! ------------------------------------------------------------------
  p%tag = 1
  tgt%sub = 11
  tgt%val = 22

  !$omp target enter data map(to: p)
  allocate (p%alloc[*], source = tgt)
  err = 0

  !$omp target map(mapper(my_co), tofrom: p) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated (p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 11 .or. p%alloc%val /= 22) then
      err = 2
    else
      p%alloc%sub = 110
      p%alloc%val = 220
    end if
  !$omp end target

  if (err /= 0) stop 1
  if (p%alloc%sub /= 110 .or. p%alloc%val /= 220) stop 2

  !$omp target exit data map(delete: p)
  deallocate (p%alloc)

  ! ------------------------------------------------------------------
  ! Case 2: Coarray allocatable component: target enter/exit data with
  !         declare mapper 'my_co', bare target, and inner component map.
  ! ------------------------------------------------------------------
  p%tag = 2
  tgt%sub = 55
  tgt%val = 66
  allocate (p%alloc[*], source = tgt)
  err = 0

  !$omp target enter data map(mapper(my_co), to: p)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }

  !$omp target map(tofrom: err)
    if (.not. allocated (p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 55 .or. p%alloc%val /= 66) then
      err = 2
    end if
  !$omp end target
  if (err /= 0) stop 3

  !$omp target map(tofrom: p%alloc%sub) map(tofrom: err)
    if (.not. allocated (p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 55) then
      err = 2
    else
      p%alloc%sub = 550
    end if
  !$omp end target
  if (err /= 0) stop 4

  !$omp target exit data map(mapper(my_co), from: p)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
  if (p%alloc%sub /= 550 .or. p%alloc%val /= 66) stop 5

  ! ------------------------------------------------------------------
  ! Case 3: Partial inner mapper (only v%sub) + standalone mapper on
  !         coarray component without mapping the outer struct.
  ! ------------------------------------------------------------------
  p%alloc%sub = 33
  p%alloc%val = 44
  err = 0

  !$omp target map(mapper(my_co_sub), tofrom: p) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated (p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 33) then
      err = 2
    else
      p%alloc%sub = 330
    end if
  !$omp end target
  if (err /= 0) stop 6
  if (p%alloc%sub /= 330 .or. p%alloc%val /= 44) stop 7

  err = 0
  !$omp target map(mapper(inner), tofrom: p%alloc) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated (p%alloc)) then
      err = 1
    else if (p%alloc%sub /= 330 .or. p%alloc%val /= 44) then
      err = 2
    else
      p%alloc%sub = 331
      p%alloc%val = 441
    end if
  !$omp end target
  if (err /= 0) stop 8
  if (p%alloc%sub /= 331 .or. p%alloc%val /= 441) stop 9

  p%alloc%sub = 71
  p%alloc%val = 72
  call test_dummy_co (p)
  deallocate (p%alloc)

  ! ------------------------------------------------------------------
  ! Case 4: Non-coarray scalar allocatable component.
  ! ------------------------------------------------------------------
  ps%tag = 4
  allocate (ps%salloc, source = t2 (12, 23))
  err = 0

  !$omp target map(mapper(my_sc), tofrom: ps) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated (ps%salloc)) then
      err = 1
    else if (ps%salloc%sub /= 12 .or. ps%salloc%val /= 23) then
      err = 2
    else
      ps%salloc%sub = 120
      ps%salloc%val = 230
    end if
  !$omp end target
  if (err /= 0) stop 10
  if (ps%salloc%sub /= 120 .or. ps%salloc%val /= 230) stop 11

  !$omp target enter data map(mapper(my_sc), to: ps)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
  !$omp target map(tofrom: ps%salloc%sub) map(tofrom: err)
    if (.not. allocated (ps%salloc)) then
      err = 1
    else if (ps%salloc%sub /= 120) then
      err = 2
    else
      ps%salloc%sub = 121
    end if
  !$omp end target
  if (err /= 0) stop 12
  !$omp target exit data map(mapper(my_sc), from: ps)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
  if (ps%salloc%sub /= 121 .or. ps%salloc%val /= 230) stop 13

  ps%salloc%sub = 81
  ps%salloc%val = 82
  call test_dummy_sc (ps)
  deallocate (ps%salloc)

  ! ------------------------------------------------------------------
  ! Case 5: Multiple allocatable components: explicitly mapped ones use
  !         their mapper while unmentioned ones are still deep-mapped.
  ! ------------------------------------------------------------------
  pt%tag = 5
  allocate (pt%mapped_co[*], source = t2 (1, 2))
  allocate (pt%deep_co[*], source = t2 (3, 4))
  allocate (pt%mapped_sc, source = t2 (5, 6))
  allocate (pt%deep_sc, source = t2 (7, 8))
  err = 0

  !$omp target map(mapper(my_two), tofrom: pt) map(tofrom: err)  ! { dg-message "sorry, unimplemented: pointer attachment with user-defined mapper for the allocated component of type 'TYPE\\(t2\\)'" }
    if (.not. allocated (pt%mapped_co) .or. .not. allocated (pt%deep_co) &
        .or. .not. allocated (pt%mapped_sc) .or. .not. allocated (pt%deep_sc)) then
      err = 1
    else if (pt%mapped_co%sub /= 1 .or. pt%mapped_co%val /= 2 &
             .or. pt%deep_co%sub /= 3 .or. pt%deep_co%val /= 4 &
             .or. pt%mapped_sc%sub /= 5 .or. pt%mapped_sc%val /= 6 &
             .or. pt%deep_sc%sub /= 7 .or. pt%deep_sc%val /= 8) then
      err = 2
    else
      pt%mapped_co%sub = 10
      pt%mapped_co%val = 20
      pt%deep_co%sub = 30
      pt%deep_co%val = 40
      pt%mapped_sc%sub = 50
      pt%mapped_sc%val = 60
      pt%deep_sc%sub = 70
      pt%deep_sc%val = 80
    end if
  !$omp end target
  if (err /= 0) stop 14
  if (pt%mapped_co%sub /= 10 .or. pt%mapped_co%val /= 20) stop 15
  if (pt%deep_co%sub /= 30 .or. pt%deep_co%val /= 40) stop 16
  if (pt%mapped_sc%sub /= 50 .or. pt%mapped_sc%val /= 60) stop 17
  if (pt%deep_sc%sub /= 70 .or. pt%deep_sc%val /= 80) stop 18

  deallocate (pt%mapped_co, pt%deep_co, pt%mapped_sc, pt%deep_sc)
end program test_declare_mapper_alloc_overlap
