! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

subroutine tp_read (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  !$omp threadprivate (tp)
  do concurrent (i = 1:n)
    b(i) = tp + i ! { dg-warning "Reference to threadprivate variable 'tp' at .1. keeps DO CONCURRENT serial" }
  end do
end subroutine tp_read

subroutine tp_common (b, n)
  integer :: n, i, ct
  integer :: b(n)
  common /tpc/ ct
  !$omp threadprivate (/tpc/)
  do concurrent (i = 1:n)
    b(i) = ct * i ! { dg-warning "Reference to threadprivate variable 'ct'" }
  end do
end subroutine tp_common

subroutine tp_part_def (n)
  integer :: n, i
  integer, save :: tpa(100)
  !$omp threadprivate (tpa)
  do concurrent (i = 1:n)
    tpa(i) = i ! { dg-warning "Reference to threadprivate variable 'tpa'" }
  end do
end subroutine tp_part_def

subroutine tp_block_bound (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  !$omp threadprivate (tp)
  do concurrent (i = 1:n)
    block
      integer :: t(tp) ! { dg-warning "Reference to threadprivate variable 'tp'" }
      t = i
      b(i) = sum (t)
    end block
  end do
end subroutine tp_block_bound

subroutine tp_char_len (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  !$omp threadprivate (tp)
  do concurrent (i = 1:n)
    block
      character(len=tp) :: s ! { dg-warning "Reference to threadprivate variable 'tp'" }
      b(i) = len (s) + i
    end block
  end do
end subroutine tp_char_len

subroutine tp_local_init (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  !$omp threadprivate (tp)
  do concurrent (i = 1:n) local_init (tp)
    tp = tp + i ! { dg-warning "Reference to threadprivate variable 'tp'" }
    b(i) = tp
  end do
end subroutine tp_local_init

subroutine tp_mask (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  !$omp threadprivate (tp)
  do concurrent (i = 1:n, tp > 0) ! { dg-warning "Reference to threadprivate variable 'tp'" }
    b(i) = i
  end do
end subroutine tp_mask

subroutine control (b, n)
  integer :: n, i
  integer :: b(n)
  integer, save :: tp
  do concurrent (i = 1:n)
    b(i) = tp + i
  end do
end subroutine control

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
