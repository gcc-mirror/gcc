! { dg-do run }
!
! PR 125012
!
program p
  implicit none
  integer :: i, s
  s = 0
  !$omp metadirective when (implementation={vendor(gnu)}: parallel do reduction(+:s)) default(nothing)
  do i = 1, 10
    associate (a => f(i))
      if (a%v == 3) goto 10
      s = s + a%v
10    continue
    end associate
  end do
  if (s /= 52) stop 1
  !$omp begin metadirective when (user={condition(s > 0)}: parallel num_threads(1)) default(nothing)
  associate (a => f(11))
    s = a%v
  end associate
  !$omp end metadirective
  if (s /= 11) stop 2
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
