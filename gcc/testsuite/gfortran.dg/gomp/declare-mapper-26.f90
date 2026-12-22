! { dg-do compile }

! Test that the OpenMP declare_mapper restriction diagnostics for same-type
! and cyclic mapper invocations remain enforced when mappers are imported from
! a module (as well as locally for non-placeholder variables of the same type):
!   "No instance of type can be mapped as part of the mapper, either directly
!    or indirectly through another base language type, except the instance var
!    that is passed as the list item. If a set of declare_mapper directives
!    results in a cyclic definition then the behavior is unspecified."

module m_self_comp
  implicit none
  type node_t
    type(node_t), pointer :: next => null()
    integer :: x
  end type node_t
  !$omp declare mapper(node_t :: v) map(v%x, v%next)
end module m_self_comp

module m_same_type_named
  implicit none
  type node2_t
    type(node2_t), pointer :: next => null()
    integer :: x
  end type node2_t
  !$omp declare mapper(m1 : node2_t :: v) map(mapper(m2), tofrom: v%next) map(v%x)
  !$omp declare mapper(m2 : node2_t :: v) map(v%x)
end module m_same_type_named

module m_other_var
  implicit none
  type item_t
    integer :: x
  end type item_t
  type(item_t) :: g_item
  !$omp declare mapper(item_t :: v) map(tofrom: v%x, g_item)
end module m_other_var

module m_cyclic
  implicit none
  type t1
    integer :: x
    type(t2), allocatable :: b
  end type t1
  type t2
    integer :: y
    type(t1), allocatable :: a
  end type t2
  !$omp declare mapper(t1 :: v) map(tofrom: v%x, v%b)
  !$omp declare mapper(t2 :: v) map(tofrom: v%y, v%a)
end module m_cyclic

subroutine test_mod_self_comp ()
  use m_self_comp  ! { dg-error "'default' mapper is invoking mapper 'default' for the same type 'TYPE\\(node_t\\)' at .1." }
  implicit none
  type(node_t) :: n

  !$omp target map(tofrom: n)  ! { dg-note "Invoking clause here" }
    n%x = 1
  !$omp end target
end subroutine test_mod_self_comp

subroutine test_mod_same_type_named ()
  use m_same_type_named  ! { dg-error "'m1' mapper is invoking mapper 'm2' for the same type 'TYPE\\(node2_t\\)' at .1." }
  implicit none
  type(node2_t) :: n

  !$omp target map(mapper(m1), tofrom: n)  ! { dg-note "Invoking clause here" }
    n%x = 1
  !$omp end target
end subroutine test_mod_same_type_named

subroutine test_mod_other_var ()
  use m_other_var  ! { dg-error "'default' mapper is invoking mapper 'default' for the same type 'TYPE\\(item_t\\)' at .1." }
  implicit none
  type(item_t) :: a

  !$omp target map(tofrom: a)  ! { dg-note "Invoking clause here" }
    a%x = 1
  !$omp end target
end subroutine test_mod_other_var

subroutine test_mod_cyclic ()
  use m_cyclic  ! { dg-error "Cyclic mapper invocation: 'default' mapper for type 'TYPE\\(t2\\)' invokes mapper 'default' for type 'TYPE\\(t1\\)' at .1. but a mapper for that type was invoked before" }
  implicit none
  type(t1) :: obj1

  !$omp target map(tofrom: obj1)  ! { dg-note "Invoking clause here" }
    obj1%x = 1
  !$omp end target
end subroutine test_mod_cyclic

subroutine test_local_other_var ()
  implicit none
  type loc_t
    integer :: x
  end type loc_t
  type(loc_t) :: a, b
  !$omp declare mapper(loc_t :: v) map(tofrom: v%x, b)  ! { dg-error "'default' mapper is invoking mapper 'default' for the same type 'TYPE\\(loc_t\\)' at .1." }

  !$omp target map(tofrom: a)  ! { dg-note "Invoking clause here" }
    a%x = 1
  !$omp end target
end subroutine test_local_other_var
