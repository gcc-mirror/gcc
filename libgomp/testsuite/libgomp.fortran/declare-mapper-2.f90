! { dg-xfail-run-if "TODO" { ! { offload_device } } }
! { dg-additional-options "-fdump-tree-original" }

! When running on the host, it fails with:
!   SIGSEGV: Segmentation fault - invalid memory reference.
! valgrind reporting this as "Invalid read of size 4"

! Review comment 2: gfc_omp_instantiate_mapper (gcc/fortran/openmp.cc)
!
! The iterator namespace `ns` (from clause->u2.ns) is never assigned to
! new_clause->u2.ns (nor is ns->refs incremented) for either the
! pointer_map_needed_p clause or the expanded mapper clauses. As a result,
! gfc_trans_omp_clauses sees n->u2.ns == NULL, skips start_iterator_group,
! omits the OMP_ITERATOR loop, and leaves `i` unbound/uninitialized.

program test_mapper_with_iterator
  implicit none
  type t
    integer, pointer :: data(:)
  end type
  !$omp declare mapper(m: t :: v) map(tofrom: v, v%data)

  integer, parameter :: n = 4
  type(t) :: arr(n)
  integer :: j

  do j = 1, n
    allocate(arr(j)%data, source=[j, -j])
  end do
    
  !$omp target map(iterator(i=1:n), mapper(m), tofrom: arr(i))
!   .... which produces the same tree code as for ...
!  !$omp target map(iterator(i=1:n), tofrom: arr(i), arr(i)%data)
    do j = 1, n
      arr(j)%data(1) = arr(j)%data(1) + 10
    end do
  !$omp end target

  do j = 1, n
    if (any (arr(j)%data /= [j + 10, -j])) &
      stop 1
  end do

  do j = 1, n
    deallocate(arr(j)%data)
  end do
end program

! { dg-final { scan-tree-dump "#pragma omp target map\\(iterator\\(integer\\(kind=4\\) i=1:4:1\\):tofrom:arr\\\[\\(\\(integer\\(kind=.\\)\\) &arr\\\[.*i.? \\+ -1\\\] - \\(integer\\(kind=.\\)\\) &arr\\) / (?:36|64)\\\] \\\[len: (?:36|64)\\\]\\) map\\(firstprivate:arr \\\[pointer assign, bias: 0\\\]\\)" "original" } }
