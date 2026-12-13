! { dg-do compile }
! { dg-options "-fdec -O" }
!
! PR fortran/129363 - reject passing Hollerith to polymorphic,
!                     derived type and assumed type dummies

module m
  implicit none
  type t
  end type t
contains
  subroutine unlimited (x)
    class(*) x
  end
  integer function unlimited_f (y)
    class(*) y
  end
  subroutine class_t (x)
    class(t) x
  end
  subroutine type_t (x)
    type(t) x
  end
  subroutine type_star (x)
    type(*) x
  end

  subroutine bind_c (x) bind(c)
    character(*) :: x
  end

  subroutine char_value (x)
    character(*), value :: x
  end

  subroutine char_kind4 (x)
    character(1,kind=4) :: x
  end

  subroutine int_ar (x)
    integer :: x(..)
  end

  subroutine int_as (x)
    integer :: x(:)
  end

  subroutine test
    integer :: i
    logical :: l = .true.
    call unlimited (x='HERMAN')
    call unlimited (x=6HHERMAN) ! { dg-error "not supported as actual argument to polymorphic dummy" }
    i = unlimited_f(y='HERMAN')
    i = unlimited_f(y=6HHERMAN) ! { dg-error "not supported as actual argument to polymorphic dummy" }
    call class_t   (x=6HHERMAN) ! { dg-error "not supported as actual argument to polymorphic dummy" }
    call type_t    (x=6HHERMAN) ! { dg-error "not supported as actual argument to derived type dummy" }
    call type_star (x=6HHERMAN) ! { dg-error "not supported as actual argument to assumed type dummy" }
    call bind_c    (x='HERMAN')
    call bind_c    (x=6HHERMAN) ! { dg-error "not supported as actual argument to procedure with BIND" }
    call char_value(x=4HABCD)   ! { dg-error "which has the VALUE attribute" }
    call char_kind4(x=4HABCD)   ! { dg-error "not supported as actual argument to character dummy" }
    call int_ar    (x=4HABCD)   ! { dg-error "not supported as actual argument to assumed-rank dummy" }
    call int_as    (x=4HABCD)   ! { dg-error "Rank mismatch" }
    print *, merge(4HABCD,4HEFGH,l)! { dg-error "not permitted as actual argument" }
    print *, spread(6HHERMAN,1,1)  ! { dg-error "not permitted as actual argument" }
    print *, reshape([1h(,1hi,1h4,1h)],[4]) ! { dg-error "not permitted as actual argument" }
  end

  subroutine bad_allocate
    class(*), allocatable :: x
    type t
       class(*), allocatable :: x
    end type t
    type(t) :: u
    allocate (x, source=4HABCD) ! { dg-error "is type incompatible with source-expr" }
    allocate (x,   mold=4HABCD) ! { dg-error "is type incompatible with source-expr" }
    x =   4HABCD  ! { dg-error "Cannot convert HOLLERITH to CLASS" }
    u = t(4HABCD) ! { dg-error "not allowed in structure constructor" }
  end
end

! The following might be fragile w.r.t. the last error message
subroutine bla
  associate (x => 4HABCD) ! { dg-error "cannot be a Hollerith constant" }
  end associate           ! { dg-error "Expecting END SUBROUTINE statement" }
end
