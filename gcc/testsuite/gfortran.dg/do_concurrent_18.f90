! { dg-do compile }
!
! PR 129038

module m
contains
  function f()
    integer f(3)
    integer i
    do concurrent (i=1:3) default(none) ! { dg-error "not specified in a locality spec" }
      f(i) = i ! { dg-error "not specified in a locality spec" }
    end do
  end function

  function g()
    integer, allocatable :: g(:)
    integer i
    allocate (g(3))
    do concurrent (i=1:3) local(g) ! { dg-error "ALLOCATABLE attribute not permitted" }
      g(i) = i
    end do
  end function

  subroutine s
    integer i
    do concurrent (i=1:3) local(h) ! { dg-error "Expected variable name" }
    end do
    do concurrent (i=1:3) shared(h) ! { dg-error "Expected variable name" }
    end do
    do concurrent (i=1:3) local_init(h) ! { dg-error "Expected variable name" }
    end do
  end subroutine

  integer function h()
    h = 1
  end function
end module
