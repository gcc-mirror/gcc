! Review comment 4: gfc_omp_instantiate_mapper (gcc/fortran/openmp.cc)
!
! The recursive call for nested mappers passes `outer_map_type` instead of
! `&new_map_type`. Here, mypoints_t's mapper decays `tofrom` to `alloc` for
! `v%scratch`, but passing `outer_map_type` (tofrom) into myvec_t's mapper
! maps `p%scratch` and `p%scratch%data(:)` as `tofrom`, overwriting host
! memory on target exit.

program test_nested_mapper_decay
  implicit none
  type myvec_t
    integer, allocatable :: data(:)
    integer, pointer :: pdata(:)
  end type
  type mypoints_t
    type(myvec_t) :: scratch
  end type

  !$omp declare mapper(myvec_t :: v) map(v, v%data(:), v%pdata)
  !$omp declare mapper(mypoints_t :: v) map(alloc: v%scratch)

  logical :: is_usm
  type(mypoints_t) :: p

  is_usm = .false.
  !$omp target map(to: is_usm)
    is_usm = .true.
  !$omp end target

  allocate(p%scratch%pdata(5))
  p%scratch%data = [1,2,3,4]
  p%scratch%pdata = 42

  !$omp target map(tofrom: p)
    p%scratch%data = [6,7,8,9]
    p%scratch%pdata = 99
  !$omp end target

  if (.not. is_usm) then
    if (any (p%scratch%data /= [1,2,3,4])) &
      stop 1
    if (any (p%scratch%pdata /= 42)) &
      stop 2
  else
    if (any (p%scratch%data /= [6,7,8,9])) &
      stop 3
    if (any (p%scratch%pdata /= 99)) &
      stop 4
  endif
  deallocate(p%scratch%data)
end program
