! { dg-do compile }
!
! This test gathers a list of constraints that are the last to be satisfied from
! the 'neg' directory in comment #10 of PR82173.
!
! Contributed by Jerry Delisle  <jvdelisle@gcc.gnu.org>
!
! R733: a type parameter default value is a scalar-int-constant-expr.
module m12
  integer :: var = 3
  type :: t(n)
    integer, len :: n = var  ! { dg-error "shall be a scalar-int-constant-expr" }
    integer :: v(n)
  end type
end module

! C745: a SEQUENCE type shall not have any type parameter.
module m13
  type :: t(n)  ! { dg-error "shall not have any type parameter" }
    sequence
    integer, len :: n = 1
    integer :: v(3)
  end type
end module

! C1802: a derived type with the BIND attribute shall not have type parameters.
module m14
  use iso_c_binding
  type, bind(c) :: t(n)  ! { dg-error "with the BIND attribute shall not have type parameters" }
    integer, len :: n = 1
    integer(c_int) :: v
  end type
end module

! C759: a type-param-value in a component-def-stmt shall be a colon or a component
! specification expression.
subroutine n15
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 1
    real(k) :: v(n)
  end type
  type :: holder(n)
    integer, len :: n = 1
    type(t(4, *)) :: c          ! { dg-error "a colon or a component specification expression." }
  end type

  type (holder(2)) :: x
  print *, size (x%c%v)
end

! C797: a type-param-spec is required for a parameter that has no default value.
module m18
  type :: t1(n)
    integer, len :: n
    integer :: v(n)
  end type
  type :: t2(k,n)
    integer, kind :: k = 4
    integer, len :: n
    integer(kind = k) :: v(n)
  end type
  type :: t3(n1,n2,n3)
    integer, len :: n1
    integer, len :: n2 = 5
    integer, len :: n3
    integer :: v(n1,n2)
  end type
end module
subroutine n18
  use m18
  type(t1) :: a                  ! { dg-error "has no default value" }
  type(t2) :: b                  ! { dg-error "has no default value" }
  type(t3) :: c                  ! { dg-error "has no default value" }
  type(t3(n1=5)) :: d            ! { dg-error "does not have a default value" }
  type(t3(n2=5)) :: e            ! { dg-error "does not have a default value" }
  type(t3(n1=5,n3=5)) :: f
end subroutine

! C799: each keyword shall be the name of a type parameter of the type.
module m20
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 1
    real(k) :: v(n)
  end type
end module
subroutine n20
  use m20
  type(t(4, nope=3)) :: x  ! { dg-error "does not correspond to a name" }
  type(t(8, 3)) :: y
  type(t(8, nope=3)) :: z  ! { dg-error "does not correspond to a name" }
  x%v = 0.0                ! { dg-error "nonderived-type variable" }
  y%v = 0.0
  z%v = 0.0                ! { dg-error "nonderived-type variable" }
end subroutine

! C791: all length type parameters of a final subroutine's dummy argument shall be assumed.
module m31
  type :: t1(n)
    integer, len :: n = 1
    integer :: v(n)
  contains
    final :: fin1
  end type
  type :: t2(k, n)
    integer, len :: n = 1
    integer, kind :: k = 4
    integer(kind = k) :: v(n)
  contains
    final :: fin2
  end type
contains
  subroutine fin1 (a)  ! { dg-error "must be assumed" }
    type(t1(3)), intent(inout) :: a
  end subroutine
  subroutine fin2 (a)  ! { dg-error "must be assumed" }
    type(t2(8,*)), intent(inout) :: a
  end subroutine
end module

! F2023 10.2.2.3 p4: nondeferred type parameters of the pointer shall equal those of the target.
module m36
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 1
    real(k) :: v(n)
  end type
end module
subroutine n36
  use m36
  type(t(4, 3)), pointer :: ptr
  type(t(4, 5)), target :: tgt
  tgt%v = 0.0
  ptr => tgt   ! { dg-error "Mismatched type parameters" }
end subroutine

! F2023 15.4.2.2 (4)(e): a procedure with a PDT dummy argument requires an explicit interface.
module m37
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 1
    real(k) :: v(n)
  end type
end module
subroutine n37
  use m37
  type(t(4, 3)) :: a
  integer :: i_sum, external_fcn
  a%v = 1.0
  call external_sub (a)      ! { dg-error "requires an explicit interface" }
  i_sum = external_fcn (a)   ! { dg-error "requires an explicit interface" }
  call use_internal_fcn (internal_fcn)
contains
  function internal_fcn (arg) result (res)
    use m37
    integer :: res
    type(t(4, 3)) :: arg
    res = sum (arg%v)
  end function
  subroutine use_internal_fcn (fcn)
    integer :: fcn, ans
    ans = fcn (a)            ! { dg-error "requires an explicit interface" }
  end subroutine
end subroutine

subroutine external_sub (a)
  use m37
  type(t(4, *)), intent(in) :: a
  print *, a%n
end subroutine

function external_fcn (arg) result (res)
  use m37
  integer :: res
  type(t(4, 3)) :: arg
  res = sum (arg%v)
end function

! F2023 7.5.3.1 p5 / 10.1.12 (12): a type parameter may be used as a primary
! in a specification expression in the derived-type-def, but only a KIND type
! parameter may be used in a CONSTANT expression - and a kind selector
! requires a constant expression.
module m45
  type :: t(n)
    integer, len :: n = 4
    real(n) :: v          ! { dg-error "contains a LEN parameter" }
  end type
end module

! F2023 10.1.12 (12): a kind type parameter used in a constant expression shall be PREVIOUSLY declared.
module m46
  type :: t(a, b)
    integer, kind :: a = b    ! { dg-error "shall be PREVIOUSLY declared" }
    integer, kind :: b = 4
    real(a) :: v
  end type
end module

! R733: a type parameter default value shall be a constant expression, not just a
! simple variable reference.  A named constant and a constant array element are valid.
module m50
  use iso_fortran_env
  integer :: var = 3
  integer, parameter :: p = 4
  type :: t(n)
    integer, len :: n = var + 1  ! { dg-error "shall be a scalar-int-constant-expr" }
    integer :: v(n)
  end type
  type :: u(k)
    integer, kind :: k = p                    ! valid: named constant
    real(k) :: v
  end type
  type :: w(k2)
    integer, kind :: k2 = character_kinds(1)  ! valid: constant array element
    real(k2) :: v
  end type
  type :: x(k3)
    integer, kind :: k3 = kind(0.0d0)         ! valid: intrinsic inquiry function
    real(k3) :: v
  end type
end module

! C799: a keyword that names an ordinary data component is not a type parameter.
subroutine n51
  type :: t(k, n)
    integer, kind :: k = 4
    integer, len :: n = 1
    integer :: v
  end type
  type(t(4, v=3)) :: x    ! { dg-error "does not correspond to a name" }
  type(t(4, n=3)) :: y    ! valid
  y%v = 0.0
end subroutine

! Forward reference error followed by a LEN parameter in a kind selector.  The
! first error must not leave stale state that hides the second.
module m52
  type :: t(a, b, n)
    integer, kind :: a = b    ! { dg-error "shall be PREVIOUSLY declared" }
    integer, kind :: b = 4
    integer, len :: n = 2
    real(n) :: w              ! { dg-error "contains a LEN parameter" }
  end type

! F2023 10.1.12 (12): in an extension, a kind type parameter of the parent type
! is previously declared, so a default value may refer to it (t2); a forward
! reference to a later kind type parameter of the extension is still an error.
  type :: t1(a)
    integer, kind :: a
    real(kind = a) :: r
  end type
  type, extends(t1) :: t2(b)
    integer, kind :: b = a
    real(kind = b) :: s
  end type
  type, extends(t1) :: t3(c, d)
    integer, kind :: c = d    ! { dg-error "shall be PREVIOUSLY declared" }
    integer, kind :: d = 4
    real(kind = c) :: x
  end type
end module

! A procedure with a PDT dummy argument whose interface is explicit must be accepted, including
! intrinsic subroutines, which do not need an explicit interface.
subroutine n53
  use iso_c_binding
  use m37
  type(t(4, 3)), target :: a
  type(c_ptr) :: cp
  type(t(4, 3)), pointer :: p
  cp = c_loc (a)
  call c_f_pointer (cp, p)
end subroutine
