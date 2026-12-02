! { dg-do compile }
! { dg-options "-fopenmp -fcray-pointer -fdo-concurrent-to-openmp=host -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  type tp
    integer, pointer :: p(:)
  end type
contains
  elemental subroutine esplit (x, h)
    integer, intent(in) :: x
    integer, intent(out) :: h
    h = x / 100
  end subroutine

  pure subroutine split (x, h)
    integer, intent(in) :: x
    integer, intent(out) :: h
    h = x / 100
  end subroutine

  subroutine elemental_out (a, b, n, h)
    integer :: n, a(n), b(n), i, h
    do concurrent (i = 1:n)
      call esplit (a(i), h) ! { dg-warning "Definition of 'h' by the elemental call at .1." }
      b(i) = h
    end do
  end subroutine

  subroutine elemental_out_part (a, b, n)
    integer :: n, a(n), b(n), i
    do concurrent (i = 1:n)
      call esplit (a(i), b(i))
    end do
  end subroutine

  subroutine pure_out (a, b, n, h)
    integer :: n, a(n), b(n), i, h
    do concurrent (i = 1:n)
      call split (a(i), h)
      b(i) = h
    end do
  end subroutine

  subroutine nested_index (a, b, d, n)
    integer :: n, a(n,3), b(3), d(n), i, j
    do concurrent (i = 1:n)
      j = 2 * i
      d(i) = j
      do concurrent (j = 1:3)
        b(j) = a(i,j) ! { dg-warning "Definition of 'b' at .1., which another iteration may also define" }
      end do
    end do
  end subroutine

  subroutine nested_forall_index (a, b, d, n)
    integer :: n, a(n,3), b(3), d(n), i, j
    do concurrent (i = 1:n)
      j = 2 * i
      d(i) = j
      forall (j = 1:3) b(j) = a(i,j) ! { dg-warning "Definition of 'b' at .1., which another iteration may also define" }
    end do
  end subroutine

  subroutine nested_own (a, d, n, j)
    integer :: n, a(n,3), d(n), i, j
    do concurrent (i = 1:n)
      do concurrent (j = 1:3)
        a(i,j) = j
      end do
      d(i) = j
    end do
  end subroutine

  subroutine assoc_def (b, n, t)
    integer :: n, b(n), i, t
    associate (u => t)
      do concurrent (i = 1:n) ! { dg-warning "DO CONCURRENT at .1. defines 'u', which cannot be given a private copy" }
        u = i
        b(i) = u
      end do
    end associate
  end subroutine

  subroutine label_in_block (b, n, t)
    integer :: n, b(n), i, k, t, s
    do concurrent (i = 1:n) local(k, s)
      t = i
      if (mod (i, 2) == 0) then
        s = 0
        do 10 k = 1, 3
          s = s + k
10      continue
      end if
      b(i) = t
    end do
  end subroutine

  subroutine label_skips_def (b, n, t)
    integer :: n, b(n), i, t
    do concurrent (i = 1:n) ! { dg-warning "references 't' before every iteration defines it" }
      if (mod (i, 2) == 0) goto 20
      t = i
20    continue
      b(i) = t
    end do
  end subroutine

  subroutine label_skips_inner_def (b, n, s, t)
    integer :: n, b(n), i, s, t
    do concurrent (i = 1:n) ! { dg-warning "references 's' before every iteration defines it" }
      t = i
      if (mod (i, 3) == 0) then
        if (mod (i, 2) == 0) goto 30
        s = i
30      continue
        b(i) = s + t
      end if
    end do
  end subroutine

  subroutine mask_def (a, b, n, t)
    integer :: n, a(n), b(n), i, t
    do concurrent (i = 1:n, t > 0) ! { dg-warning "stays serial because its body defines a variable that its mask references" }
      t = a(i)
      b(i) = t
    end do
  end subroutine

  subroutine mask_call (a, b, n)
    integer :: n, a(n), b(n), i, u
    do concurrent (i = 1:n, ok (i)) ! { dg-warning "stays serial because its body defines a variable that its mask references, or the mask references a procedure" }
      u = a(i)
      b(i) = u
    end do
  contains
    pure logical function ok (k)
      integer, intent(in) :: k
      ok = k > 0
    end function
  end subroutine

  subroutine mask_ptr_comp (a, c, n, st)
    integer :: n, c(n), i
    integer, target :: a(n)
    type(tp) :: st
    do concurrent (i = 1:n-2, a(i+1) > 0) ! { dg-warning "stays serial because its body defines a variable that its mask references" }
      st%p(i+2) = 0
      c(i) = 1
    end do
  end subroutine

  subroutine mask_equivalence (c, n)
    integer :: n, c(n), i, e(100), q(100)
    equivalence (e, q)
    q = 1
    do concurrent (i = 1:98, e(i+1) > 0) ! { dg-warning "stays serial because its body defines a variable that its mask references" }
      q(i+2) = 0
      c(i) = 1
    end do
  end subroutine

  subroutine mask_cray (c, n, q)
    integer :: n, c(n), i, q(n), cpa(n)
    pointer (pt, cpa)
    pt = loc (q)
    do concurrent (i = 1:n-2, cpa(i+1) > 0) ! { dg-warning "stays serial because its body defines a variable that its mask references" }
      q(i+2) = 0
      c(i) = 1
    end do
  end subroutine

  subroutine mask_target (a, c, n)
    integer :: n, c(n), i
    integer, target :: a(n)
    do concurrent (i = 1:n, a(i) > 0)
      c(i) = 1
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 6 "original" } }
