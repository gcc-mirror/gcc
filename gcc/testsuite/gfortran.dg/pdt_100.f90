! { dg-do run }
!
! PR 129670

module m1
  type, abstract :: pde(npde)
    integer, len :: npde
  end type
end module

module m2
  use m1
  type, extends(pde) :: ns
  end type
contains
  subroutine alloc (p, n)
    class(pde(:)), allocatable :: p
    integer :: n
    allocate (ns(npde=n) :: p)
  end subroutine
end module

module m3
  use m1
  type :: foo
    class(pde(:)), pointer :: p
  end type
end module

program test
  use m2
  call sub
contains
  subroutine sub
    use m3
    class(pde(:)), allocatable :: y
    call alloc (y, 3)
    if (.not. allocated (y)) stop 1
    if (y%npde /= 3) stop 2
  end subroutine
end program
