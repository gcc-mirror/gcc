! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
contains
  subroutine assumed_type (x, b, n)
    type(*), intent(in) :: x(:)
    integer :: n, b(n), i
    do concurrent (i = 1:n)
      b(i) = size (x) + i
    end do
  end subroutine

  subroutine local_init (c, b)
    integer :: c(4), b(100), i
    do concurrent (i = 1:100) local_init(c)
      c(1) = i
      b(i) = sum (c)
    end do
  end subroutine

  function pointer_result (n)
    integer, intent(in) :: n
    integer, pointer :: pointer_result(:)
    integer :: i
    allocate (pointer_result(n))
    do concurrent (i = 1:n)
      pointer_result(i) = i
    end do
  end function
end module m

! Only the loop of local_init is offloaded.
! { dg-final { scan-tree-dump-times "#pragma omp target" 1 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 3 "original" } }
! { dg-final { scan-tree-dump "target map\\(to:\\*c\\)" "original" } }
