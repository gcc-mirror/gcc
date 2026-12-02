! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=host -Wdo-concurrent-to-openmp -fno-automatic -fdump-tree-original" }
! { dg-warning "overwrites .-frecursive." "" { target *-*-* } 0 }
!
! PR 128590

module m1
  implicit none
  integer :: u(4)
end module

module m2
  use m1
  implicit none
contains
  subroutine data_local (b, n)
    integer :: n, b(n), i, t
    data t /0/
    do concurrent (i = 1:n) local(t)
      t = i
      b(i) = t
    end do
  end subroutine

  subroutine data_local_init (b, n)
    integer :: n, b(n), i, t
    data t /0/
    do concurrent (i = 1:n) local_init(t)
      t = t + i
      b(i) = t
    end do
  end subroutine

  subroutine use_local (b, n)
    integer :: n, b(n), i
    do concurrent (i = 1:n) local(u)
      u = i
      b(i) = u(1)
    end do
  end subroutine

  subroutine nested_data (b, n)
    integer :: n, b(n), i, j, t
    data t /0/
    do concurrent (i = 1:n)
      do concurrent (j = 1:1) local(t)
        t = i
        b(i) = t
      end do
    end do
  end subroutine

  subroutine automatic_local (b, n)
    integer :: n, b(n), i, j, t
    do concurrent (i = 1:n) local(t)
      do concurrent (j = 1:1) local_init(t)
        t = t + i
      end do
      b(i) = 0
    end do
  end subroutine
end module

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 5 "original" } }
! { dg-final { scan-tree-dump-times "static integer\\(kind=4\\) t\[ ;\]" 4 "original" } }
