! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=host -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
  type t
    integer :: a, x, y
  end type
contains
  subroutine assoc_section (s, b, n)
    integer :: n, b(n), i
    type(t) :: s(n)
    do concurrent (i = 1:n)
      associate (x => s(1:i)%a) ! { dg-warning "Definition of 's' at .1., which another iteration may also define" }
        x(1) = i
        b(i) = x(1)
      end associate
    end do
  end subroutine

  subroutine range_part (a, b, n)
    integer :: n, a(n), b(n), i
    do concurrent (i = 1:n)
      a(1:min (i, 3)) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(1)
    end do
  end subroutine

  subroutine mod_part (a, b, n)
    integer :: n, a(2), b(n), i
    do concurrent (i = 1:n)
      a(mod (i, 2) + 1) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(mod (i, 2) + 1)
    end do
  end subroutine

  subroutine mod_index_var (a, b, n)
    integer :: n, a(2), b(n), i, k
    do concurrent (i = 1:n)
      k = mod (i, 2) + 1
      a(k) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(k)
    end do
  end subroutine

  subroutine missing_index (a, b, n, m)
    integer :: n, m, a(n), b(n,m), i, j
    do concurrent (j = 1:m, i = 1:n)
      a(i) = j ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i,j) = a(i)
    end do
  end subroutine

  subroutine offsets (a, b, n)
    integer :: n, a(n+1), b(n), i
    do concurrent (i = 1:n)
      a(i) = 1
      a(i+1) = 2 ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(i)
    end do
  end subroutine

  subroutine defined_offset (a, b, n)
    integer :: n, a(2*n), b(n), i, k
    do concurrent (i = 1:n)
      k = mod (i, 2)
      a(i + k) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(i + k)
    end do
  end subroutine

  subroutine read_other (a, c, idx, n)
    integer :: n, a(n,n), c(n,n), idx(n), i, j
    do concurrent (j = 1:n)
      do i = 1, n
        a(idx(i),idx(j)) = a(i,j) + c(i,j) ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      end do
    end do
  end subroutine

  subroutine accumulator (s, n)
    integer :: n, i
    type(t) :: s
    do concurrent (i = 1:n)
      s%a = s%a + i ! { dg-warning "Definition of 's' at .1., which another iteration may also define" }
    end do
  end subroutine

  subroutine local_init_cond (a, b, n, k)
    integer :: n, a(n), b(n), i, k
    do concurrent (i = 1:n) local_init(k)
      if (mod (i, 2) == 0) k = i
      a(k) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(k)
    end do
  end subroutine

  subroutine local_init_late (a, b, n, k)
    integer :: n, a(n), b(n), i, k
    do concurrent (i = 1:n) local_init(k)
      a(k) = i ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
      b(i) = a(k)
      k = i
    end do
  end subroutine

  subroutine own (a, b, n)
    integer :: n, a(n), b(n), i
    do concurrent (i = 1:n)
      a(i) = i
      b(i) = a(i)
    end do
  end subroutine

  subroutine own_row (a, n)
    integer :: n, a(n,4), i, j
    do concurrent (i = 1:n)
      forall (j = 1:4, i /= j) a(i,j) = i * j
      if (i == n) a(i,i) = -i
    end do
  end subroutine

  subroutine scatter (a, c, idx, n)
    integer :: n, a(n,n), c(n,n), idx(n), i, j
    do concurrent (j = 1:n)
      do i = 1, n
        a(idx(i),j) = a(idx(i),j) + c(i,j)
      end do
    end do
  end subroutine

  subroutine write_only (a, n)
    integer :: n, a(2), i
    do concurrent (i = 1:n)
      a(mod (i, 2) + 1) = i
    end do
  end subroutine

  subroutine index_var (a, b, n)
    integer :: n, a(2*n), b(n), i, k
    do concurrent (i = 1:n)
      k = 2 * i - 1
      a(k) = i
      b(i) = a(k)
    end do
  end subroutine

  subroutine local_index_var (a, b, n)
    integer :: n, a(2*n), b(n), i, k
    do concurrent (i = 1:n) local(k)
      k = 2 * i - 1
      a(k) = i
      b(i) = a(k)
    end do
  end subroutine

  subroutine components (s, b, n)
    integer :: n, b(n), i
    type(t) :: s(n)
    do concurrent (i = 1:n)
      s(i)%x = i
      s(i)%y = -i
      b(i) = s(i)%x
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 7 "original" } }
