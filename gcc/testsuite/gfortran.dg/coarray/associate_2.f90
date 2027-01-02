! { dg-do run }
!
! PR 125012
!
program p
  use iso_fortran_env
  implicit none
  type(team_type) :: tm
  integer, allocatable :: co[:], co2(:)[:]
  form team (1, tm)
  change team (tm)
    associate (a => f(3))
      allocate (co[*], source=a%v)
      if (co /= 3) stop 1
    end associate
    allocate (co2(4)[*], source=0)
  end team
  if (allocated (co) .or. allocated (co2)) stop 2
contains
  function f(i) result(r)
    integer, intent(in) :: i
    type t
      integer :: v
    end type
    type(t) :: r
    r%v = i
  end function
end program
