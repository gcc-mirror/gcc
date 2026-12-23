! { dg-do run }
!
! PR 129373

! The storage is larger than -fmax-stack-var-size allows by default.
program main
  implicit none
  if (f (3) /= 3 + 2 + 1) stop 1
contains
  recursive integer function f (n) result (r)
    integer, intent(in) :: n
    integer :: a(20000), b(20000)
    equivalence (a, b)
    a = n
    r = 0
    if (n > 1) r = f (n - 1)
    r = r + b(20000)
  end function
end program
