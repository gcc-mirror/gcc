! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fmax-stack-var-size=16 -fdump-tree-original" }
! { dg-warning "overwrites '-frecursive'" "" { target *-*-* } 0 }
!
! PR 128590

subroutine static_local (b, n)
  integer :: n, i, j
  integer :: b(n)
  do concurrent (i = 1:n)
    block
      integer :: t(64)
      do j = 1, 64
        t(j) = i
      end do
      b(i) = sum (t)
    end block
  end do
end subroutine static_local

subroutine data_local (b, n)
  integer :: n, i
  integer :: b(n)
  do concurrent (i = 1:n)
    block
      integer :: t
      data t /3/
      b(i) = t
    end block
  end do
end subroutine data_local

subroutine label_assign (b, n)
  integer :: n, i, k
  integer :: b(n)
  do concurrent (i = 1:n)
    assign 10 to k ! { dg-warning "Deleted feature: ASSIGN" }
    goto k (10) ! { dg-warning "Deleted feature: Assigned GOTO" }
10  b(i) = 1
  end do
end subroutine label_assign

subroutine open_err (b, n)
  integer :: n, i
  integer :: b(n)
  open (10, file='x', status='old', err=20) ! { dg-warning "Label at .1. is not in the same block" }
  do concurrent (i = 1:n)
    b(i) = i
20 end do ! { dg-warning "Label at .1. is not in the same block" }
! { dg-warning "ignoring loop annotation" "" { target *-*-* } .-1 }
end subroutine open_err

! { dg-final { scan-tree-dump-not "#pragma omp parallel" "original" } }
