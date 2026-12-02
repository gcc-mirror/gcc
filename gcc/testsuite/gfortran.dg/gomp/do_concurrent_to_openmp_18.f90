! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
contains
  subroutine mask_def (a, b, t)
    integer :: a(100), b(100), i, t
    do concurrent (i = 1:100, a(i) > 0)
      t = a(i)
      b(i) = t
    end do
  end subroutine

  subroutine mask_alias (a, n)
    integer :: n, i
    integer :: a(n)
    associate (v => a)
      do concurrent (i = 2:n, v(i-1) > 0)
        a(i) = -a(i)
      end do
    end associate
  end subroutine

  subroutine mask_reduce (a, b, s)
    integer :: a(10), b(10), i, s
    do concurrent (i = 1:10, s > 0) reduce(+:s)
      b(i) = a(i) + s - s
    end do
  end subroutine
end module m

! Only mask_def is lowered, on the host.
! { dg-final { scan-tree-dump-not "#pragma omp target" "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
