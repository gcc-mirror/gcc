! { dg-do run }
! PR fortran/82173
! A CHARACTER array initializer of a PDT component with a parameterized kind
! keeps the kind of its elements; the component takes the instance kind.
module m5
  implicit none
  type :: t(kc)
    integer, kind :: kc = 1
    character(kind=kc, len=2) :: c(2) = ['ab', 'cd']
  end type
  type(t(4)) :: mv
end module

program p
  use m5
  implicit none
  type(t(4)) :: v
  if (kind (v%c) /= 4 .or. len (v%c) /= 2) stop 1
  if (v%c(1) /= 4_'ab' .or. v%c(2) /= 4_'cd') stop 2
  if (kind (mv%c) /= 4 .or. mv%c(1) /= 4_'ab') stop 3
end program
