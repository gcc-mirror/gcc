! { dg-do compile }
! { dg-options "-fopenmp -fdo-concurrent-to-openmp=host -fno-automatic -Wdo-concurrent-to-openmp -fdump-tree-original" }
! { dg-warning "overwrites '-frecursive' implied by" "" { target *-*-* } 0 }
!
! PR 129373

pure subroutine s (x, n)
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: x(n)
  integer :: i
  do concurrent (i = 1:n)
    block
      integer :: k
      k = x(i)
      x(i) = k + 1
    end block
  end do
end subroutine

recursive subroutine r (x, n)
  implicit none
  integer, intent(in) :: n
  integer, intent(inout) :: x(n)
  integer :: i
  do concurrent (i = 1:n)
    block
      integer :: k
      k = x(i)
      x(i) = k + 1
    end block
  end do
end subroutine

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 2 "original" } }
! { dg-final { scan-tree-dump-not "static integer" "original" } }
