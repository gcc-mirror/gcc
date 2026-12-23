! { dg-do run }
!
! PR 129038

! The copy does not evaluate the string length again.
program main
  implicit none
  character(5) :: c(3), r(2)
  integer :: k
  c = 'abcde'
  k = 5
  call s1 (c, k, 3)
  k = 5
  call s2 (c, k)
  if (any (c /= 'abcde')) stop 1
contains
  subroutine s1 (c, n, m)
    integer :: n, m, i
    character(n) :: c(m)
    n = n - 2
    do concurrent (i = 1:2) local_init(c) shared(r)
      c(3)(i:i) = '*'
      r(i) = c(3)
    end do
    if (len (c) /= 5) stop 2
    if (any (r /= ['*bcde', 'a*cde'])) stop 3
  end subroutine
  subroutine s2 (c, n)
    integer :: n, i
    character(n) :: c(:)
    n = n - 2
    do concurrent (i = 1:2) local_init(c) shared(r)
      c(3)(i:i) = '*'
      r(i) = c(3)
    end do
    if (len (c) /= 5) stop 4
    if (any (r /= ['*bcde', 'a*cde'])) stop 5
  end subroutine
end program
