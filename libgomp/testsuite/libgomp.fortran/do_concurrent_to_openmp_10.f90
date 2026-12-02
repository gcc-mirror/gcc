! { dg-do run }
! { dg-additional-sources do_concurrent_to_openmp_10_aux.f90 }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

module limits_m
  implicit none
  interface
    pure integer function ext (k)
      integer, intent(in) :: k
    end function
  end interface
contains
  subroutine pure_limit (n, b)
    integer :: n, b(:), i
    do concurrent (i = 1:ext (n))
      b(i) = i
    end do
  end subroutine

  subroutine assumed_size_limit (y, b)
    integer :: y(*), b(:), i
    do concurrent (i = y(1):y(2))
      b(i) = i
    end do
  end subroutine

  subroutine redefined_limit (b)
    integer :: b(:), i, n
    n = size (b)
    do concurrent (i = 1:n)
      n = 7
      b(i) = i
    end do
    if (n /= 7) stop 1
  end subroutine
end module

program p
  use limits_m
  implicit none
  integer, parameter :: m = 100000
  integer :: b(m), i

  b = 0
  call pure_limit (m, b)
  if (any (b /= [(i, i = 1, m)])) stop 2
  b = 0
  call assumed_size_limit ([1, m], b)
  if (any (b /= [(i, i = 1, m)])) stop 3
  b = 0
  call redefined_limit (b)
  if (any (b /= [(i, i = 1, m)])) stop 4
end program
