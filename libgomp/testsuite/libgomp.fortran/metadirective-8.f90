! { dg-do run }
!
! PR 125012
!
program p
  implicit none
  integer :: s
  s = 0
  !$omp metadirective when (user={condition(s == 0)}: parallel num_threads(1)) default(parallel num_threads(1))
    select type (a => f(3))
    type is (integer)
      s = s + a
    class default
      stop 1
    end select
    s = s + 1
  !$omp end parallel
  if (s /= 4) stop 2
  !$omp begin metadirective when (user={condition(s > 0)}: parallel num_threads(1)) default(nothing)
    select type (a => f(5))
    type is (integer)
      associate (b => f(6))
        s = a
      end associate
    end select
    s = s + 1
  !$omp end metadirective
  if (s /= 6) stop 3
contains
  function f(i) result(r)
    integer, intent(in) :: i
    class(*), allocatable :: r
    allocate (r, source=i)
  end function
end program
