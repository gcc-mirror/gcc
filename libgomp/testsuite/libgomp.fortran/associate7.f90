! { dg-do run }
!
! PR 129002

program main
  implicit none
  character(5) :: f = 'hello'
  character(len=:), allocatable :: d
  integer :: n, m
  call s (f)
  d = 'world!'
  associate (ch => d)
    n = -1; m = -1
    !$omp target map(to: ch) map(from: n, m)
    n = len (ch); m = index (ch, 'o')
    !$omp end target
    if (n /= 6 .or. m /= 2) stop 5
  end associate
contains
  subroutine s (str)
    character(*) :: str
    integer :: n, m
    n = -1; m = -1
    associate (ch => str)
      !$omp target data map(to: ch)
      !$omp target map(from: n, m)
      n = len (ch); m = index (ch, 'l')
      !$omp end target
      !$omp end target data
    end associate
    if (n /= 5 .or. m /= 3) stop 1
    n = -1
    associate (ch => str)
      !$omp target defaultmap(firstprivate: aggregate) map(from: n, m)
      n = len (ch); m = index (ch, 'l')
      !$omp end target
    end associate
    if (n /= 5 .or. m /= 3) stop 2
    n = -1
    associate (ch => str)
      !$omp target map(from: n, m)
      n = len (ch); m = index (ch, 'l')
      !$omp end target
    end associate
    if (n /= 5 .or. m /= 3) stop 3
    n = -1
    !$omp target map(from: n, m)
    n = len (str); m = index (str, 'l')
    !$omp end target
    if (n /= 5 .or. m /= 3) stop 4
  end subroutine
end program
