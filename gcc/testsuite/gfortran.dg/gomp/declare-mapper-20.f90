! { dg-do compile }

! Test that mapping polymorphic CLASS(t) list items with a user-defined
! mapper emits a sorry instead of ICEing on a missing _data reference.

subroutine test_polymorphic (x)
  implicit none

  type t
    integer :: a
  end type t

  type holder_t
    class(t), allocatable :: c
  end type holder_t

  !$omp declare mapper(t :: v) map(v%a)
  !$omp declare mapper(my_map : t :: v) map(v%a)

  class(t) :: x
  type(holder_t) :: h

  !$omp target map(x)  ! { dg-message "sorry, unimplemented: mapping polymorphic list items with a mapper is not yet supported" }
  !$omp end target

  !$omp target map(h%c)  ! { dg-message "sorry, unimplemented: mapping polymorphic list items with a mapper is not yet supported" }
  !$omp end target

  !$omp target enter data map(mapper(my_map), to: x)  ! { dg-message "sorry, unimplemented: mapping polymorphic list items with a mapper is not yet supported" }
end subroutine test_polymorphic
