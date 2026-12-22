! { dg-do compile }

! Test that mapping whole array variables (where clause->expr is NULL) with a
! user-defined mapper diagnoses the unsupported array-valued error instead of
! ICEing during component translation.

subroutine test_whole_arrays (darr)
  implicit none

  type t
    integer :: x
  end type t

  !$omp declare mapper(t :: v) map(v%x)

  type(t) :: arr(10)
  type(t), allocatable :: aarr(:)
  type(t), pointer :: parr(:)
  type(t) :: darr(:)

  !$omp target map(arr)  ! { dg-error "Sorry, mapping array-valued list items with a mapper is not yet supported" }
    arr(1)%x = 1
  !$omp end target

  !$omp target enter data map(to: aarr)  ! { dg-error "Sorry, mapping array-valued list items with a mapper is not yet supported" }

  !$omp target data map(parr)  ! { dg-error "Sorry, mapping array-valued list items with a mapper is not yet supported" }
    block; end block
  !$omp end target data

  !$omp target exit data map(from: darr)  ! { dg-error "Sorry, mapping array-valued list items with a mapper is not yet supported" }
end subroutine test_whole_arrays
