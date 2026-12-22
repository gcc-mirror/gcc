! OpenMP 6.1 declare_mapper restriction violations (Fortran 2023):
! "No instance of type can be mapped as part of the mapper, either directly or
!  indirectly through another base language type, except the instance var that
!  is passed as the list item. If a set of declare_mapper directives results in
!  a cyclic definition then the behavior is unspecified."
!
! Note: Replace `declare_mapper` with `declare mapper` if testing a compiler
! that only accepts the pre-6.0 two-word spelling.

! 1. Indirect mapping of type(t1) through another derived type(t2)
!    (without needing a second declare_mapper).
subroutine test_indirect_via_other_type()
  implicit none

  type :: t1
    integer :: x
    type(t2), allocatable :: b
  end type t1

  type :: t2
    integer :: y
    type(t1) :: a
  end type t2

  ! Indirectly maps v%b%a (an instance of t1) via v%b (of type t2)
  !$omp declare_mapper(m1 : t1 :: v) map(tofrom: v%x, v%b)

  ! Explicitly maps v%b%a (an instance of t1) reached through type t2
  !$omp declare_mapper(m1_explicit : t1 :: v) map(tofrom: v%x, v%b%a)

  type(t1) :: obj

  !$omp target map(mapper(m1), tofrom: obj)
    obj%x = 1
  !$omp end target

  !$omp target map(mapper(m1_explicit), tofrom: obj)
    obj%x = 2
  !$omp end target
end subroutine test_indirect_via_other_type

! 2. Cyclic default declare_mapper definitions across two distinct types
!    (t1 -> t2 -> t1).
subroutine test_cyclic_default_mappers()
  implicit none

  type :: t1
    integer :: x
    type(t2), allocatable :: b
  end type t1

  type :: t2
    integer :: y
    type(t1), allocatable :: a
  end type t2

  !$omp declare_mapper(default : t1 :: v) map(tofrom: v%x, v%b) ! { dg-error "Cyclic mapper invocation: 'default' mapper for type 'TYPE\\(t1\\)' invokes mapper 'default' for type 'TYPE\\(t2\\)' at .1. but a mapper for that type was invoked before" }
  !$omp declare_mapper(default : t2 :: v) map(tofrom: v%y, v%a) ! { dg-error "Cyclic mapper invocation: 'default' mapper for type 'TYPE\\(t2\\)' invokes mapper 'default' for type 'TYPE\\(t1\\)' at .1. but a mapper for that type was invoked before" }

  type(t1) :: obj1
  type(t2) :: obj2

  !$omp target map(tofrom: obj1)
    obj1%x = 1
  !$omp end target

  !$omp target map(tofrom: obj2)
    obj2%y = 2
  !$omp end target
end subroutine test_cyclic_default_mappers

! 3. Cyclic named declare_mapper definitions across two distinct types
!    (m1 on t1 -> m2 on t2 -> m1 on t1).
subroutine test_cyclic_named_mappers()
  implicit none

  type :: t1
    integer :: x
    type(t2), pointer :: b => null()
  end type t1

  type :: t2
    integer :: y
    type(t1), pointer :: a => null()
  end type t2

  !$omp declare_mapper(m1 : t1 :: v) map(tofrom: v%x) map(mapper(m2), tofrom: v%b)  ! { dg-error "Cyclic mapper invocation: 'm1' mapper for type 'TYPE\\(t1\\)' invokes mapper 'm2' for type 'TYPE\\(t2\\)' at .1. but a mapper for that type was invoked before" }
  !$omp declare_mapper(m2 : t2 :: v) map(tofrom: v%y) map(mapper(m1), tofrom: v%a)  ! { dg-error "Cyclic mapper invocation: 'm2' mapper for type 'TYPE\\(t2\\)' invokes mapper 'm1' for type 'TYPE\\(t1\\)' at .1. but a mapper for that type was invoked before" }

  type(t1) :: obj1
  type(t2) :: obj2

  !$omp target map(mapper(m1), tofrom: obj1)
    obj1%x = 1
  !$omp end target

  !$omp target map(mapper(m2), tofrom: obj2)
    obj2%y = 2
  !$omp end target
end subroutine test_cyclic_named_mappers

! 4. Indirect mapping of type(base) through an extended derived type(derived)
!    whose parent component is of type(base).
subroutine test_indirect_via_extends()
  implicit none

  type :: base
    integer :: x
    type(derived), allocatable :: child
  end type base

  type, extends(base) :: derived
    integer :: y
  end type derived

  ! Mapping v%child (type derived) indirectly maps its parent component v%child%base
  !$omp declare_mapper(m_base : base :: v) map(tofrom: v%x, v%child)

  type(base) :: obj

  !$omp target map(mapper(m_base), tofrom: obj)
    obj%x = 1
  !$omp end target
end subroutine test_indirect_via_extends

! ----

! Review comment 5: gfc_omp_instantiate_mapper (gcc/fortran/openmp.cc)
!
! 1. Mutually recursive mappers of cycle length >= 2 bypass the 1-step guard
!    `resolved_udm != udm` and recurse infinitely until stack overflow.
! 2. On every nested mapper invocation (even non-cyclic), the temporary
!    `new_clause` and `new_clause->expr` allocated for the recursive call
!    are never linked into *outlistp and never freed.

subroutine test_mutual_recursion()
  implicit none
  type node_t
    type(node_t), pointer :: next => null()
    integer :: x
  end type

  ! Cycle of length 2: m1 -> m2 -> m1 -> ...
  !$omp declare mapper(m1: node_t :: v) map(mapper(m2), tofrom: v%next) map(v%x)  ! { dg-error "'m1' mapper is invoking mapper 'm2' for the same type 'TYPE\\(node_t\\)' at .1." }
  !$omp declare mapper(m2: node_t :: v) map(mapper(m1), tofrom: v%next) map(v%x)

  !$omp declare mapper(m3: node_t :: v) map(mapper(m3), tofrom: v%next) map(v%x)  ! { dg-error "'m3' mapper is invoking mapper 'm3' for the same type 'TYPE\\(node_t\\)' at .1." }
  !$omp declare mapper(m4: node_t :: v) map(tofrom: v%next) map(v%x)
  !$omp declare mapper(node_t :: v) map(mapper(m4), tofrom: v%next) map(v%x)  ! { dg-error "'default' mapper is invoking mapper 'm4' for the same type 'TYPE\\(node_t\\)' at .1." }

  type(node_t) :: n
  !$omp target map(tofrom: n)
    n%x = 1
  !$omp end target

  !$omp target map(mapper(m3), tofrom: n)
    n%x = 1
  !$omp end target

  !$omp target map(mapper(m1), tofrom: n)
    n%x = 1
  !$omp end target
end subroutine

subroutine test_nested_leak()
  implicit none
  type inner_t
    integer :: x
  end type
  type outer_t
    type(inner_t) :: in
  end type

  !$omp declare mapper(inner_t :: v) map(v%x)
  !$omp declare mapper(outer_t :: v) map(v%in)

  type(outer_t) :: o
  !$omp target map(o)
    o%in%x = 1
  !$omp end target
end subroutine
