! { dg-do compile }
! { dg-options "-fcoarray=single" }
! SELECT TYPE and ASSOCIATE names of a polymorphic entity whose declared type
! has a coarray component are not themselves coarrays (C525), so they are valid.
module tm
  type :: t
    integer :: i
    integer, allocatable :: a[:]
  end type
end module

subroutine s(x)
  use tm
  class(t) :: x
  select type (y => x)
  class is (t)
    y%i = 1
  end select
  associate (z => x)
    z%i = 2
  end associate
end subroutine
