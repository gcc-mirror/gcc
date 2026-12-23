! { dg-do run }
! { dg-options "-fno-automatic" }
!
! PR 129373

module m
  implicit none
contains
  recursive subroutine ea (n, r)
    integer, intent(in) :: n
    integer, intent(inout) :: r
    integer :: loc
    character(len=:), allocatable :: s
    loc = n
    s = repeat ('x', n)
    if (n > 1) call eb (n - 1, r)
    r = r + loc + len (s)
    return
  entry eb (n, r)
    loc = 2 * n
    s = 'yy'
    if (n > 1) call ea (n - 1, r)
    r = r + loc + len (s)
  end subroutine
end module

program main
  use m
  implicit none
  integer :: i, r
  do i = 1, 3
    if (f (4) /= 4 + 3 + 2 + 1) stop 1
    if (g (3) /= 'xxx') stop 2
    r = 0
    call ea (4, r)
    if (r /= 8 + 8 + 4 + 4) stop 4
    if (h (4) /= 4 + 3 + 2 + 1) stop 5
    if (k () /= i) stop 6
  end do
contains
  recursive integer function f (n) result (r)
    integer, intent(in) :: n
    integer, allocatable :: a(:)
    allocate (a(n))
    a = n
    r = 0
    if (n > 1) r = f (n - 1)
    r = r + a(n)
  end function
  recursive function g (n) result (s)
    integer, intent(in) :: n
    character(len=:), allocatable :: s, t
    t = repeat ('x', n)
    if (n > 1) then
      s = g (n - 1)
      s = t(1:1) // s
    else
      s = t
    end if
    if (len (t) /= n) stop 3
  end function
  recursive integer function h (n) result (r)
    integer, intent(in) :: n
    integer :: a, b
    equivalence (a, b)
    a = n
    r = 0
    if (n > 1) r = h (n - 1)
    r = r + b
  end function
  recursive integer function k () result (r)
    integer, save :: a
    integer :: b
    equivalence (a, b)
    if (i == 1) b = 0
    b = b + 1
    r = a
  end function
end program
