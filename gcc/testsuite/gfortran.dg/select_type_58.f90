! { dg-do run }
! { dg-additional-options "-O2" }
!
! PR fortran/130040 - SELECT TYPE temporary of pointer to function result

module minimal
  implicit none

  type :: base
    integer :: indv(6) = -1
  end type

  type, extends(base) :: child
  end type

  type(base), target :: mybase

contains

  function get() result(sld)
    class(base), pointer :: sld
    sld => mybase
  end function

  subroutine calc()
    select type (sld => get())
    class is (child)
      continue
    class default
      sld%indv = 0
    end select
  end subroutine

end module

program test
  use minimal
  implicit none
  call calc ()
  if (any (mybase% indv /= 0)) stop 1
end
