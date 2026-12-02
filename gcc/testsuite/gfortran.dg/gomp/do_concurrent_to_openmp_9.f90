! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp" }
! PR 128590
!
! -Wdo-concurrent-to-openmp says why a DO CONCURRENT construct stays
! serial or runs on the host.

module m
  implicit none
contains
  pure real function f (x)
    real, intent(in) :: x
    f = x + 1.0
  end function f

  pure subroutine in_pure (a, n)
    integer, intent(in) :: n
    real, intent(inout) :: a(n)
    integer :: i
    do concurrent (i = 1:n) ! { dg-warning "runs on the host because procedure 'in_pure' may itself run on the device" }
       a(i) = a(i) * 2.0
    end do
  end subroutine in_pure
end module m

subroutine reasons (a, b, n, s, idx, p)
  use m
  integer :: n, i, idx
  real :: a(n), b(n), s, tmp(3)
  real, pointer :: p(:)
  real, allocatable :: w(:)

  do concurrent (i = 1:n-1, a(i+1) > 0.0) ! { dg-warning "stays serial because its body defines a variable that its mask references" }
     a(i) = -a(i)
  end do

  do concurrent (i = 1:n)
     print *, a(i) ! { dg-warning "Input/output statement at .1. keeps DO CONCURRENT serial" }
  end do

  do concurrent (i = 1:n)
     tmp(1) = a(i) ! { dg-warning "Definition of 'tmp' at .1., which another iteration may also define, keeps DO CONCURRENT serial" }
     b(i) = tmp(1)
  end do

  do concurrent (i = 1:n) ! { dg-warning "references 's' before every iteration defines it" }
     s = s + a(i)
  end do

  do concurrent (i = 1:n)
     allocate (w(2)) ! { dg-warning "Allocation, pointer assignment or association of .w. at .1. keeps DO CONCURRENT serial" }
     b(i) = 1.0
     deallocate (w)
  end do

  do concurrent (i = 1:n)
     b(i) = f (a(i)) ! { dg-warning "Reference to 'f' at .1. keeps DO CONCURRENT on the host" }
  end do

  do concurrent (i = 1:n) ! { dg-warning "runs on the host because only some iterations may define 'idx'" }
     if (a(i) == 3.0) idx = i
  end do

  do concurrent (i = 1:n)
     p(i) = 0.0 ! { dg-warning "Variable 'p' at .1. cannot be mapped implicitly" }
  end do

  ! Lowered; no warning.
  do concurrent (i = 1:n)
     b(i) = a(i)
  end do
end subroutine reasons

subroutine branch_into (a, n)
  integer :: n, i
  real :: a(n)
  if (n > 2) goto 10 ! { dg-warning "Label at .1. is not in the same block" }
! { dg-warning "branches into it" "" { target *-*-* } .-1 }
  do concurrent (i = 1:n) ! { dg-warning "stays serial because the statement at .2. branches into it" }
     a(i) = 2.0
10 end do ! { dg-warning "Label at .1. is not in the same block" }
! { dg-warning "ignoring loop annotation" "" { target *-*-* } .-1 }
end subroutine branch_into
