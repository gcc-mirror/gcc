! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
!
! PR 128590

module m
  type t
    integer, pointer :: w(:)
  end type
  type u
    integer, allocatable :: q(:)
  end type
contains
  pure subroutine set_const (k)
    integer, intent(out) :: k
    k = 1
  end subroutine

  pure integer function apply (g)
    interface
      pure integer function g ()
      end function
    end interface
    apply = g ()
  end function

  subroutine ptr_component (v, a, b, n)
    integer :: n, i
    type(t) :: v
    integer, target :: a(n)
    integer :: b(n)
    do concurrent (i = 1:n)
      v%w(1:i) => a(1:i)
      b(i) = size (v%w)
    end do
  end subroutine

  subroutine call_index (a, b, n)
    integer :: n, i, k
    integer :: a(n), b(n)
    do concurrent (i = 1:n)
      k = 2 * i
      call set_const (k)
      b(k) = a(i)
    end do
  end subroutine

  subroutine stat (x, b, n)
    integer :: n, i, st
    type(u) :: x(n)
    integer :: b(n)
    do concurrent (i = 1:n)
      allocate (x(i)%q(4), stat=st)
      b(i) = st
    end do
  end subroutine

  real function f (a)
    real, intent(in) :: a(:)
    integer :: i
    f = 0
    do concurrent (i = 1:size (a))
      if (a(i) > 0.0) f = f + a(i)
    end do
  end function

  subroutine proc_arg (a, b, n)
    integer :: n, i, t
    integer :: a(n), b(n)
    do concurrent (i = 1:n)
      t = a(i)
      b(i) = apply (g)
    end do
  contains
    pure integer function g ()
      g = t
    end function
  end subroutine

  subroutine equiv (a, b, n)
    integer :: n, i, x, y
    integer :: a(n), b(n)
    equivalence (x, y)
    do concurrent (i = 1:n)
      x = a(i)
      b(i) = y
    end do
  end subroutine

  subroutine block_exit (a, b, s, n)
    integer :: n, i
    real :: a(n), b(n), s
    do concurrent (i = 1:n)
      blk: block
        if (a(i) <= 0.0) exit blk
        s = 0.0
      end block blk
      b(i) = s
    end do
  end subroutine
end module m

! Only the loop of stat is lowered.
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
! { dg-final { scan-tree-dump "lastprivate\\(conditional:st\\)" "original" } }
