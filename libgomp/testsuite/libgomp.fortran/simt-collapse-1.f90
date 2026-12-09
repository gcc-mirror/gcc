! Check that offloaded simd collapse(n) DO loops that are not composite get
! a SIMT region, and leave the DO variables with their values after
! sequential execution of the nest.  The DO variables are implicitly
! lastprivate, except in t_int_x, which has an explicit lastprivate clause.
! They are declare target variables; simt-collapse-2.f90 has the composite
! form and mapped DO variables.  Each nest runs once on the host into REF
! and once offloaded into BUF, and the elements visited and the final
! values must match.  For a nest with no iterations, only that nothing is
! visited is checked.  In t_inner and t_inner_tri, the nest has a third
! loop that is not collapsed; its DO variable is private, so its final
! value is not checked.

! { dg-do run }
! { dg-additional-options "-O2" }
! { dg-skip-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } }
! { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } }
! { dg-additional-options "-foffload-options=-fdump-tree-optimized" { target { offload_target_amdgcn || offload_target_nvptx } } }

module simt_collapse_1_m
  implicit none
  integer, parameter :: sz = 50000
  integer :: buf(0:sz-1), n, m, i, j, k
  integer(2) :: j2
  integer(8) :: i8
  !$omp declare target(buf, n, m, i, j, k, j2, i8)
  integer :: ref(0:sz-1), visits
contains
  subroutine check (v1, v2, v3, r1, r2, r3)
    integer(8) :: v1, v2, v3, r1, r2, r3
    if (any (buf /= ref)) stop 1
    if (visits /= 0 .and. (v1 /= r1 .or. v2 /= r2 .or. v3 /= r3)) stop 2
  end subroutine

  subroutine t_int
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1
        ref(j*m+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 0, n - 1
      do i = 0, m - 1
        buf(j*m+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_int_x
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1
        ref(j*m+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2) lastprivate(i, j)
    do j = 0, n - 1
      do i = 0, m - 1
        buf(j*m+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_safelen8
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1
        ref(j*m+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2) safelen(8)
    do j = 0, n - 1
      do i = 0, m - 1
        buf(j*m+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_one
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 1, n
      do i = 1, m
        ref((j-1)*m+i-1) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 1, n
      do i = 1, m
        buf((j-1)*m+i-1) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_step3
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1, 3
        ref(j*(m+1)+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 0, n - 1
      do i = 0, m - 1, 3
        buf(j*(m+1)+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_outer5
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 5, n * 5, 5
      do i = 0, m - 1
        ref((j-5)*m+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 5, n * 5, 5
      do i = 0, m - 1
        buf((j-5)*m+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_down
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = m - 1, 0, -1
        ref(j*m+i) = 1; visits = visits + 1
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 0, n - 1
      do i = m - 1, 0, -1
        buf(j*m+i) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  ! The DO variables' kinds differ from each other and from the count's.
  subroutine t_kind
    integer(8) :: ri, rj
    ref = 0; visits = 0; i8 = 77; j2 = 77
    do j2 = 0, n - 1
      do i8 = 0, m - 1
        ref(j2*m+i8) = 1; visits = visits + 1
      end do
    end do
    ri = i8; rj = j2
    buf = 0; i8 = 77; j2 = 77
    !$omp target update to(buf, i8, j2)
    !$omp target
    !$omp simd collapse(2)
    do j2 = 0, n - 1
      do i8 = 0, m - 1
        buf(j2*m+i8) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i8, j2)
    call check (i8, int (j2, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine t_c3
    integer(8) :: ri, rj, rk
    ref = 0; visits = 0; i = 77; j = 77; k = 77
    do k = 0, n - 1
      do j = 0, 2
        do i = 0, m - 1
          ref((k*3+j)*m+i) = 1; visits = visits + 1
        end do
      end do
    end do
    ri = i; rj = j; rk = k
    buf = 0; i = 77; j = 77; k = 77
    !$omp target update to(buf, i, j, k)
    !$omp target
    !$omp simd collapse(3)
    do k = 0, n - 1
      do j = 0, 2
        do i = 0, m - 1
          buf((k*3+j)*m+i) = 1
        end do
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j, k)
    call check (int (i, 8), int (j, 8), int (k, 8), ri, rj, rk)
  end subroutine

  ! The innermost loop, which each lane runs in full, is not collapsed.  Its
  ! trip count N is a runtime value, so that it is not unrolled away.
  subroutine t_inner
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1
        do k = 0, n - 1
          ref((j*m+i)*n+k) = 1; visits = visits + 1
        end do
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 0, n - 1
      do i = 0, m - 1
        do k = 0, n - 1
          buf((j*m+i)*n+k) = 1
        end do
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  ! As t_inner, but the trip count of the innermost loop depends on I: row
  ! (J, I) has I + 1 elements.  The row offsets use shifts, because a
  ! division would take the one-lane fallback.
  subroutine t_inner_tri
    integer(8) :: ri, rj
    ref = 0; visits = 0; i = 77; j = 77
    do j = 0, n - 1
      do i = 0, m - 1
        do k = 0, i
          ref(j*ishft(m*(m+1), -1)+ishft(i*(i+1), -1)+k) = 1
          visits = visits + 1
        end do
      end do
    end do
    ri = i; rj = j
    buf = 0; i = 77; j = 77
    !$omp target update to(buf, i, j)
    !$omp target
    !$omp simd collapse(2)
    do j = 0, n - 1
      do i = 0, m - 1
        do k = 0, i
          buf(j*ishft(m*(m+1), -1)+ishft(i*(i+1), -1)+k) = 1
        end do
      end do
    end do
    !$omp end target
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine
end module

program main
  use simt_collapse_1_m
  implicit none
  integer :: s
  integer, parameter :: ns(10) = [5, 5, 3, 7, 2, 100, 1, 2, 0, 10]
  integer, parameter :: ms(10) = [70, 3, 64, 65, 200, 1, 1, 3, 10, 0]
  do s = 1, 10
    n = ns(s); m = ms(s)
    !$omp target update to(n, m)
    call t_int
    call t_int_x
    call t_safelen8
    call t_one
    call t_step3
    call t_outer5
    call t_down
    call t_kind
    call t_c3
    call t_inner
    call t_inner_tri
  end do
end program

! { dg-final { scan-offload-tree-dump-times "GOMP_SIMT_ENTER" 11 "optimized" { target { { offload_target_amdgcn || offload_target_nvptx } && lp64 } } } }
