! { dg-do compile }
! { dg-additional-options "-fdump-tree-gimple" }
!
! PR 129002

subroutine sub (w, n, lr)
  integer :: n
  real :: w(n)
  real :: lr
  integer :: i
  associate (eta => lr)
    !$omp target teams distribute parallel do
    do i = 1, n
      w(i) = w(i) - eta
    end do
    !$omp parallel do
    do i = 1, n
      w(i) = w(i) + eta
    end do
  end associate
end subroutine

! { dg-final { scan-tree-dump-times "#pragma omp target\[^\n\r\]* firstprivate\\(eta\\)" 1 "gimple" } }
! { dg-final { scan-tree-dump-not "map\\(\[a-z\]*:eta " "gimple" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel\[^\n\r\]* shared\\(eta\\)" 2 "gimple" } }
