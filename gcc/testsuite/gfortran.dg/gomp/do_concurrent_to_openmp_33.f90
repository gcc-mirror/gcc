! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  type :: t
    integer :: i = 0
  contains
    final :: fin
  end type t
  type :: nested
    type(t) :: c
  end type nested
  type :: alloc_comp
    type(t), allocatable :: c
  end type alloc_comp
  type :: pdt (k)
    integer, len :: k
    integer :: v(k)
  end type pdt
contains
  pure integer function f (i)
    !$omp declare target
    integer, intent(in) :: i
    f = mod (i, 5) + 1
  end function f

  pure integer function g (i)
    integer, intent(in) :: i
    g = mod (i, 5) + 1
  end function g

  pure subroutine fin (x)
    type(t), intent(inout) :: x
    x%i = -1
  end subroutine fin
end module m

! Offloaded without simd.
subroutine block_specs (a, n)
  use m, only: f
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: a(n)
  integer :: i
  do concurrent (i = 1:n)
    block
      integer :: tmp(f (i))
      tmp = i
      a(i) = sum (tmp)
    end block
  end do
  do concurrent (i = 1:n)
    block
      integer :: tmp(-f (i):3)
      tmp = i
      a(i) = sum (tmp)
    end block
  end do
  do concurrent (i = 1:n)
    block
      character(len=f (i)) :: c
      c = 'abc'
      a(i) = len (c)
    end block
  end do
end subroutine block_specs

! On the host without simd.
subroutine block_specs_host (a, n)
  use m, only: f, g, pdt
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: a(n)
  integer :: i
  do concurrent (i = 1:n)
    block
      integer :: tmp(g (i)) ! { dg-warning "Reference to 'g' at .1. keeps DO CONCURRENT on the host" }
      tmp = i
      a(i) = sum (tmp)
    end block
  end do
  do concurrent (i = 1:n)
    block
      type(pdt(f (i))) :: x
      x%v = i ! { dg-warning "Variable 'x' at .1. cannot be mapped implicitly" }
      a(i) = sum (x%v)
    end block
  end do
  do concurrent (i = 1:n)
    block
      type(pdt(:)), allocatable :: x
      allocate (pdt(f (i)) :: x) ! { dg-warning "Variable 'x' at .1. cannot be mapped implicitly" }
      a(i) = x%k
    end block
  end do
end subroutine block_specs_host

! Serial.
subroutine block_spec_ref (a, n, k)
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: a(n), k
  integer :: i
  do concurrent (i = 1:n) ! { dg-warning "references 'k' before every iteration defines it" }
    block
      integer :: tmp(k)
      tmp = i
      a(i) = sum (tmp)
    end block
    k = i
  end do
end subroutine block_spec_ref

! On the host without simd.
subroutine finalization (a, x, y, z, n)
  use m, only: t, nested, alloc_comp
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: a(n)
  type(t), intent(inout) :: x(n)
  type(nested), intent(inout) :: y(n)
  type(alloc_comp), intent(inout) :: z(n)
  integer :: i
  do concurrent (i = 1:n)
    x(i) = t (i) ! { dg-warning "Possible finalization at .1. keeps DO CONCURRENT on the host" }
  end do
  do concurrent (i = 2:n:2)
    y(i) = y(i-1) ! { dg-warning "Possible finalization at .1. keeps DO CONCURRENT on the host" }
  end do
  do concurrent (i = 2:n:2)
    z(i) = z(i-1) ! { dg-warning "Variable 'z' at .1. cannot be mapped implicitly" }
  end do
  do concurrent (i = 1:n)
    block
      type(t) :: l ! { dg-warning "Possible finalization at .1. keeps DO CONCURRENT on the host" }
      l%i = i
      a(i) = l%i
    end block
  end do
  do concurrent (i = 1:n)
    block
      type(t), allocatable :: l, k ! { dg-warning "Possible finalization at .1. keeps DO CONCURRENT on the host" }
      allocate (l, k)
      call move_alloc (l, k)
      a(i) = k%i
      deallocate (k)
    end block
  end do
end subroutine finalization

! Offloaded with simd, because nothing is finalized.
subroutine component (a, x, n)
  use m, only: t
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: a(n)
  type(t), intent(inout) :: x(n)
  integer :: i
  do concurrent (i = 1:n)
    x(i)%i = i
    a(i) = x(i)%i
  end do
end subroutine component

! The declare target procedure makes each offloaded loop also have a version
! for the host.
! { dg-final { scan-tree-dump-times "#pragma omp target" 4 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 16 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp simd" 2 "original" } }
