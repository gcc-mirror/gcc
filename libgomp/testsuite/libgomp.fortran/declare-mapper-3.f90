! { dg-do compile } 
! TODO: ^- Remove once the 'sorry' item below is implemented

! Review comment 2: gfc_omp_instantiate_mapper (gcc/fortran/openmp.cc)
!
! The iterator namespace `ns` (from clause->u2.ns) is never assigned to
! new_clause->u2.ns (nor is ns->refs incremented) for either the
! pointer_map_needed_p clause or the expanded mapper clauses. As a result,
! gfc_trans_omp_clauses sees n->u2.ns == NULL, skips start_iterator_group,
! omits the OMP_ITERATOR loop, and leaves `i` unbound/uninitialized.

! Same but now with 'allocatable' instead of 'pointer'

program test_mapper_with_iterator
  implicit none
  type t
    integer, allocatable :: data(:)
  end type
  !$omp declare mapper(m: t :: v) map(tofrom: v, v%data)

  integer, parameter :: n = 4
  type(t) :: arr(n)
  integer :: j

  do j = 1, n
    arr(j)%data = [j, -j]
  end do

  !$omp target map(iterator(i=1:n), mapper(m), tofrom: arr(i)) ! { dg-bogus "sorry, unimplemented: iterators used together with deep mapping are not supported yet" "" { xfail *-*-* } }
    do j = 1, n
      arr(j)%data(1) = arr(j)%data(1) + 10
    end do
  !$omp end target

  do j = 1, n
    if (any (arr(j)%data /= [j + 10, -j])) &
      stop 1
  end do
end program
