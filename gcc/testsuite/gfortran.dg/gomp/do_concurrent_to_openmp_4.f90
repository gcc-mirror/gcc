! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! Variables of unspecified locality that the body defines as a whole get
! a private copy per thread.  The one iteration that defines such a
! variable gives it its value after the construct, and if none does it
! keeps its value (F2018 11.1.7.5): conditional lastprivate, as plain
! lastprivate leaves the value unspecified when there are no iterations.
! A definition inside a BLOCK or IF construct precedes the references
! that follow it in that construct.

module m
  implicit none
contains
  pure subroutine split (x, hi, lo)
    real, intent(in) :: x
    real, intent(out) :: hi, lo
    hi = aint (x)
    lo = x - hi
  end subroutine split
end module m

subroutine temp_first (a, b, n)
  integer :: n, i
  real :: a(n), b(n), t1
  do concurrent (i = 1:n)
     t1 = a(i) * 2.0
     b(i) = t1 + 1.0
  end do
end subroutine temp_first

subroutine find (a, n, key, idx)
  integer :: n, i, idx
  real :: a(n), key
  do concurrent (i = 1:n)
     if (a(i) == key) idx = i
  end do
end subroutine find

subroutine inner_do (a, n)
  integer :: n, i, k
  real :: a(n,3)
  do concurrent (i = 1:n)
     do k = 1, 3
        a(i,k) = real(k)
     end do
  end do
end subroutine inner_do

subroutine by_call (a, b, c, n)
  use m
  integer :: n, i
  real :: a(n), b(n), c(n), h, l
  do concurrent (i = 1:n)
     call split (a(i), h, l)
     b(i) = h
     c(i) = l
  end do
end subroutine by_call

subroutine index_derived (a, b, n)
  integer :: n, i, k
  real :: a(n), b(2*n)
  do concurrent (i = 1:n)
     k = 2 * i
     b(k) = a(i)
  end do
end subroutine index_derived

subroutine substring (s, n)
  integer :: n, i
  character(len=100) :: s
  do concurrent (i = 1:n)
     s(i:i) = 'x'
  end do
end subroutine substring

subroutine do_in_block (a, b, n)
  integer :: n, i, jb
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     block
       do jb = 1, 3
          b(i) = b(i) + a(i) * jb
       end do
     end block
  end do
end subroutine do_in_block

subroutine do_in_if (a, b, n)
  integer :: n, i, ji
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     if (a(i) > 0.0) then
        do ji = 1, 3
           b(i) = b(i) + ji
        end do
     end if
  end do
end subroutine do_in_if

subroutine def_in_block (a, b, n)
  integer :: n, i
  real :: a(n), b(n), tb
  do concurrent (i = 1:n)
     block
       tb = 2.0 * a(i)
     end block
     b(i) = tb
  end do
end subroutine def_in_block

! { dg-final { scan-tree-dump "lastprivate\\(conditional:t1\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:idx\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:k\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:h\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:l\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:jb\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:ji\\)" "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:tb\\)" "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 9 "original" } }
! The loop in by_call calls a procedure, so it has no simd.
! { dg-final { scan-tree-dump-times "#pragma omp simd" 8 "original" } }
! { dg-final { scan-tree-dump-not "firstprivate" "original" } }
