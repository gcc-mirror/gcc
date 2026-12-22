! { dg-do compile }

! Test that same-type mapper invocation detection works when the same derived
! type is USE-associated into two distinct namespaces (yielding distinct
! gfc_symbol pointers).

module m_node
  implicit none
  type node_t
    type(node_t), pointer :: next => null()
    integer :: x
  end type node_t
end module m_node

subroutine outer_sub ()
  use m_node
  implicit none

  !$omp declare mapper(m2_map : node_t :: v) map(v%x)

  call inner_sub ()
contains
  subroutine inner_sub ()
    use m_node
    implicit none

    !$omp declare mapper(m3_map : node_t :: v) map(mapper(m2_map), tofrom: v%next) map(v%x)  ! { dg-error "'m3_map' mapper is invoking mapper 'm2_map' for the same type 'TYPE\\(node_t\\)' at .1." }

    type(node_t) :: n

    !$omp target map(mapper(m3_map), tofrom: n)  ! { dg-note "Invoking clause here" }
      n%x = 1
    !$omp end target
  end subroutine inner_sub
end subroutine outer_sub
