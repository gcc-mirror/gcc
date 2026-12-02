! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

module m
  implicit none
contains
  pure integer function f (x)
    !$omp declare target
    character(len=*), intent(in) :: x(:)
    f = sum (len_trim (x)) + 10 * len (x)
  end function

  pure subroutine s (c, b, d, n)
    !$omp declare target
    integer, intent(in) :: n
    character(len=4), intent(in) :: c(2)
    integer, intent(out) :: b(n), d(n)
    character(len=8) :: t(2)
    integer :: i, k
    do concurrent (i = 1:n) local(t, k)
      k = mod (i, 3) + 1
      b(i) = f (c(1:2)(1:k) // 'x')
      t = c(1:2)(2:k + 1) // 'yz'
      d(i) = sum (len_trim (t))
    end do
  end subroutine
end module

program p
  use m
  implicit none
  integer, parameter :: n = 1000
  character(len=4) :: c(2)
  integer :: b(n), d(n), wb(n), wd(n), i
  c = ['abcd', 'efgh']
  wb = [(12 * (mod (i, 3) + 2), i = 1, n)]
  wd = [(2 * (mod (i, 3) + 3), i = 1, n)]
  call s (c, b, d, n)
  if (any (b /= wb) .or. any (d /= wd)) stop 1
  b = 0
  d = 0
  !$omp target map(to: c) map(tofrom: b, d)
  call s (c, b, d, n)
  !$omp end target
  if (any (b /= wb) .or. any (d /= wd)) stop 2
end program
