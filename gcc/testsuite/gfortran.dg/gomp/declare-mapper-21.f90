! { dg-do compile }

! Test that instantiating a declare mapper containing an iterator modifier
! emits a sorry instead of silently dropping the iterator namespace.
! NOTE: Iterator in declare_mapper is new in OpenMP 5.2.

subroutine test_mapper_iterator ()
  implicit none

  type t
    integer :: a(4)
  end type t

  type t2
    integer :: n
    integer, pointer :: p(:)
  end type t2

  !$omp declare mapper(t :: v) map(iterator(k=1:4), tofrom: v%a(k))  ! { dg-message "sorry, unimplemented: 'iterator' modifier in DECLARE MAPPER" }
  !$omp declare mapper(m_dyn : t2 :: v) map(iterator(k=1:v%n), tofrom: v%p(k))  ! { dg-message "sorry, unimplemented: 'iterator' modifier in DECLARE MAPPER" }

  type(t) :: x
  type(t2) :: y

  !$omp target map(x)
    x%a = 1
  !$omp end target

  !$omp target map(mapper(m_dyn), tofrom: y)
    y%p(1) = 2
  !$omp end target
end subroutine test_mapper_iterator
