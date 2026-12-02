! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! Definitions that keep the serial lowering, because a shared variable
! would race and a private copy cannot be given the right value: a whole
! array, a part that does not depend on an index-name, an allocation, a
! pointer assignment, a variable of derived or character type, a variable
! that a called internal procedure can see, and a module variable when
! the body calls a procedure.  An iteration may reference a variable
! before defining it only if no other iteration defines it (F2018
! 11.1.7.5), which is usually an accumulation without REDUCE that only
! the serial lowering computes as intended, also inside a nested
! construct; a definition does not count for the references after a label
! that a branch can reach.  The inner construct of inner_reduce, though,
! can still be lowered.  The OpenMP loop would ignore !GCC$ UNROLL and
! NOVECTOR.

module m
  implicit none
  real :: modvar
contains
  pure real function f (x)
    real, intent(in) :: x
    f = x + 1.0
  end function f
  pure subroutine acc (x, y)
    real, intent(inout) :: x
    real, intent(in) :: y
    x = x + y
  end subroutine acc
end module m

subroutine whole_array (a, b, n)
  integer :: n, i
  real :: a(3,n), b(n), tmp(3)
  do concurrent (i = 1:n)
     tmp = a(:,i)
     b(i) = sum (tmp)
  end do
end subroutine whole_array

subroutine unindexed_part (a, b, n)
  integer :: n, i
  real :: a(n), b(n), tmp(3)
  do concurrent (i = 1:n)
     tmp(1) = a(i)
     b(i) = tmp(1)
  end do
end subroutine unindexed_part

subroutine component (a, b, n)
  type t
     real :: x
  end type t
  integer :: n, i
  real :: a(n), b(n)
  type(t) :: v
  do concurrent (i = 1:n)
     v%x = a(i)
     b(i) = v%x
  end do
end subroutine component

subroutine allocation (a, b, n)
  integer :: n, i
  real :: a(n), b(n)
  real, allocatable :: w(:)
  do concurrent (i = 1:n)
     allocate (w(2))
     w = a(i)
     b(i) = sum (w)
     deallocate (w)
  end do
end subroutine allocation

subroutine allocation_indexed_spec (a, b, n)
  integer :: n, i
  real :: a(n), b(n)
  real, allocatable :: w(:)
  do concurrent (i = 1:n)
     allocate (w(i))
     w = a(i)
     b(i) = sum (w)
     deallocate (w)
  end do
end subroutine allocation_indexed_spec

subroutine pointer_assign (a, b, n)
  integer :: n, i
  real, target :: a(n)
  real :: b(n)
  real, pointer :: p
  do concurrent (i = 1:n)
     p => a(i)
     b(i) = p
  end do
end subroutine pointer_assign

subroutine character_var (c, n)
  integer :: n, i
  character(len=4) :: c(n), s
  do concurrent (i = 1:n)
     s = 'abcd'
     c(i) = s
  end do
end subroutine character_var

subroutine internal_call (a, b, n)
  integer :: n, i
  real :: a(n), b(n), t
  do concurrent (i = 1:n)
     t = a(i)
     b(i) = g ()
  end do
contains
  pure real function g ()
    g = t * 2.0
  end function g
end subroutine internal_call

subroutine module_var (a, b, n)
  use m
  integer :: n, i
  real :: a(n), b(n)
  do concurrent (i = 1:n)
     modvar = a(i)
     b(i) = f (modvar)
  end do
end subroutine module_var

subroutine missing_reduce (a, n, s)
  integer :: n, i
  real :: a(n), s
  do concurrent (i = 1:n)
     if (a(i) > 0.0) s = s + a(i)
  end do
end subroutine missing_reduce

subroutine inner_reduce (a, n, total)
  integer :: n, i, j
  real :: a(n,n), total
  do concurrent (i = 1:n)
     do concurrent (j = 1:n) reduce(+:total)
        total = total + a(i,j)
     end do
  end do
end subroutine inner_reduce

subroutine inout_arg (a, n, s)
  use m
  integer :: n, i
  real :: a(n), s
  do concurrent (i = 1:n)
     call acc (s, a(i))
  end do
end subroutine inout_arg

subroutine nested_accumulation (a, n, s)
  integer :: n, i
  real :: a(n), s
  do concurrent (i = 1:n)
     block
       if (a(i) > 0.0) s = s + a(i)
     end block
  end do
end subroutine nested_accumulation

subroutine branch_loop (a, n)
  integer :: n, i, k
  real :: a(n)
  do concurrent (i = 1:n)
     k = 0
10   k = k + 1
     a(i) = a(i) + k
     if (k < 3) goto 10
  end do
end subroutine branch_loop

subroutine annotated (a, n)
  integer :: n, i
  real :: a(n)
  !GCC$ unroll 4
  do concurrent (i = 1:n)
     a(i) = 0.0
  end do
  !GCC$ novector
  do concurrent (i = 1:n)
     a(i) = 1.0
  end do
end subroutine annotated

! { dg-final { scan-tree-dump-times "#pragma omp parallel reduction\\(\\+:total\\)" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
