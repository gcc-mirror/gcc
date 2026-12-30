! { dg-do compile }
! { dg-additional-options "-std=f2008" }
!
! PR fortran/130040 - SELECT TYPE and variable definition context checks

module minimal
  implicit none

  type :: base
    integer :: indv(6) = 0
  end type

  type, extends(base) :: child
  end type

  class(base), allocatable :: x

contains

  function get() result(sld)
    class(base), pointer :: sld
  end function

  subroutine calc()
    select type (sld => get())
    class is (child)
      sld%indv = 1 ! { dg-error "Fortran 2018: .sld. at .*pointer function target" }
    class default
!     sld%indv = 0 ! dejagnu does not properly match the error here
      continue
    end select
  end subroutine

  subroutine calc2()
    select type (sel2 => (x))
    class is (child)
      sel2%indv = 1 ! { dg-error " .sel2. at .*associated to expression" }
    class default
!     sel2%indv = 0 ! dejagnu does not properly match the error here
      continue
    end select
  end subroutine

end module
