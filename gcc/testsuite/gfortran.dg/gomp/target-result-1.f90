! { dg-do compile }
! { dg-additional-options "-fdump-tree-gimple" }
!
! PR 129004

module m
contains
  function f (a) result (r)
    real(8), intent(in) :: a(:)
    real(8), allocatable :: r(:)
    integer :: i
    allocate (r, mold=a)
    !$omp target teams distribute parallel do
    do i = 1, size (a)
      r(i) = -a(i)
    end do
  end function
end module

! { dg-final { scan-tree-dump "map\\(tofrom:\\*\\(real\\(kind=8\\)\\\[0:\\\] \\* restrict\\) __result->data" "gimple" } }
