! { dg-do run }
! { dg-options "-fno-automatic" }
!
! PR 129038

module m
  implicit none
contains
  ! The string length of the copy is not static, so it is not shared
  ! between the calls.
  pure recursive integer function f (depth) result (n)
    integer, intent(in) :: depth
    character(:), pointer :: p
    character(10), target :: buf
    integer :: i, k
    buf = '0123456789'
    p => buf(1:depth + 1)
    n = 0
    do concurrent (i = 1:1) local_init(p) local(k)
      k = 0
      if (depth < 3) k = f (depth + 1)
      n = len (p) * 10 + k
    end do
  end function
end module

program main
  use m
  implicit none
  if (f (0) /= 100) stop 1
end program
