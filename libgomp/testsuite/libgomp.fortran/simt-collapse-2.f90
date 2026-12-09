! Offloaded simd collapse(n) DO loops that get a SIMT region: the composite
! form with declare target DO variables, mapped DO variables in both forms,
! and stencils on mapped arrays shaped like SPEC ACCEL swim (collapse(2))
! and seismic (collapse(3)).  With the SIMT series, values that the region
! reads, such as .omp_data_i and the loop bounds passed through it, can be
! kept in vector registers that were written before the SIMT region entry,
! where only one lane is active.  With the current series only the seismic
! routine still fails this way; the other routines pass.
!
! Each nest runs once on the host and once offloaded, and the elements
! visited, the results and the final DO variables must match.  For a nest
! with no iterations, only that nothing is visited is checked.

! { dg-do run }
! { dg-xfail-run-if "SIMT region reads vector registers written before its entry" { offload_device_gcn } }
! { dg-additional-options "-O2" }
! { dg-skip-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } }
! { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } }
! { dg-additional-options "-foffload-options=-fdump-tree-optimized" { target { offload_target_amdgcn || offload_target_nvptx } } }

module simt_collapse_2_m
  implicit none
  integer, parameter :: sz = 20000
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

  ! Composite, declare target DO variables.

  subroutine c_int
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
    !$omp target teams distribute parallel do simd collapse(2)
    do j = 0, n - 1
      do i = 0, m - 1
        buf(j*m+i) = 1
      end do
    end do
    !$omp target update from(buf, i, j)
    call check (int (i, 8), int (j, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine c_kind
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
    !$omp target teams distribute parallel do simd collapse(2)
    do j2 = 0, n - 1
      do i8 = 0, m - 1
        buf(j2*m+i8) = 1
      end do
    end do
    !$omp target update from(buf, i8, j2)
    call check (i8, int (j2, 8), 0_8, ri, rj, 0_8)
  end subroutine

  subroutine c_c3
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
    !$omp target teams distribute parallel do simd collapse(3)
    do k = 0, n - 1
      do j = 0, 2
        do i = 0, m - 1
          buf((k*3+j)*m+i) = 1
        end do
      end do
    end do
    !$omp target update from(buf, i, j, k)
    call check (int (i, 8), int (j, 8), int (k, 8), ri, rj, rk)
  end subroutine

  ! Mapped DO variables.  The composite construct is split, because an
  ! iteration variable cannot be mapped on the combined one.

  subroutine nc_mapped
    integer :: p, q
    integer(8) :: rp, rq
    ref = 0; visits = 0; p = 77; q = 77
    do q = 0, n - 1
      do p = 0, m - 1
        ref(q*m+p) = 1; visits = visits + 1
      end do
    end do
    rp = p; rq = q
    buf = 0; p = 77; q = 77
    !$omp target update to(buf)
    !$omp target map(tofrom: p, q)
    !$omp simd collapse(2)
    do q = 0, n - 1
      do p = 0, m - 1
        buf(q*m+p) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf)
    call check (int (p, 8), int (q, 8), 0_8, rp, rq, 0_8)
  end subroutine

  subroutine c_mapped
    integer :: p, q
    integer(8) :: rp, rq
    ref = 0; visits = 0; p = 77; q = 77
    do q = 0, n - 1
      do p = 0, m - 1
        ref(q*m+p) = 1; visits = visits + 1
      end do
    end do
    rp = p; rq = q
    buf = 0; p = 77; q = 77
    !$omp target update to(buf)
    !$omp target map(tofrom: p, q)
    !$omp teams distribute parallel do simd collapse(2)
    do q = 0, n - 1
      do p = 0, m - 1
        buf(q*m+p) = 1
      end do
    end do
    !$omp end target
    !$omp target update from(buf)
    call check (int (p, 8), int (q, 8), 0_8, rp, rq, 0_8)
  end subroutine

  ! swim's CALC1 shape: lanes on the first index, local DO variables.

  subroutine swim (mm, nn)
    integer :: mm, nn
    integer, allocatable :: p(:,:), u(:,:), v(:,:), cu(:,:), z(:,:), &
                            cuh(:,:), zh(:,:)
    integer :: ii, jj
    allocate (p(mm+1,nn+1), u(mm+1,nn+1), v(mm+1,nn+1), cu(mm+1,nn+1), &
              z(mm+1,nn+1), cuh(mm+1,nn+1), zh(mm+1,nn+1))
    do jj = 1, nn + 1
      do ii = 1, mm + 1
        p(ii,jj) = mod (ii * 7 + jj * 13, 101)
        u(ii,jj) = mod (ii * 3 + jj * 5, 37) - 18
        v(ii,jj) = mod (ii * 11 + jj * 2, 29) - 14
      end do
    end do
    cu = -1; z = -1; cuh = -1; zh = -1
    do jj = 1, nn
      do ii = 1, mm
        cuh(ii+1,jj) = (p(ii+1,jj) + p(ii,jj)) * u(ii+1,jj)
        zh(ii+1,jj+1) = (v(ii+1,jj+1) - v(ii,jj+1) - u(ii+1,jj+1) &
                         + u(ii+1,jj)) * (p(ii,jj) + p(ii+1,jj) &
                         + p(ii+1,jj+1) + p(ii,jj+1))
      end do
    end do
    !$omp target teams distribute parallel do simd collapse(2) &
    !$omp   map(to: p, u, v) map(tofrom: cu, z)
    do jj = 1, nn
      do ii = 1, mm
        cu(ii+1,jj) = (p(ii+1,jj) + p(ii,jj)) * u(ii+1,jj)
        z(ii+1,jj+1) = (v(ii+1,jj+1) - v(ii,jj+1) - u(ii+1,jj+1) &
                        + u(ii+1,jj)) * (p(ii,jj) + p(ii+1,jj) &
                        + p(ii+1,jj+1) + p(ii,jj+1))
      end do
    end do
    if (any (cu /= cuh) .or. any (z /= zh)) stop 3
  end subroutine

  ! seismic's velocity-update shape, collapse(3).

  subroutine seismic (nx, ny, nz)
    integer :: nx, ny, nz
    integer, allocatable :: sxx(:,:,:), sxy(:,:,:), vx(:,:,:), vxh(:,:,:)
    integer :: ii, jj, kk
    allocate (sxx(nx+1,ny+1,nz+1), sxy(nx+1,ny+1,nz+1), vx(nx,ny,nz), &
              vxh(nx,ny,nz))
    do kk = 1, nz + 1
      do jj = 1, ny + 1
        do ii = 1, nx + 1
          sxx(ii,jj,kk) = mod (ii * 5 + jj * 3 + kk * 7, 61) - 30
          sxy(ii,jj,kk) = mod (ii * 2 + jj * 9 + kk, 43) - 21
        end do
      end do
    end do
    vx = 3; vxh = 3
    do kk = 2, nz
      do jj = 2, ny
        do ii = 2, nx
          vxh(ii,jj,kk) = vxh(ii,jj,kk) &
                          + 2 * (sxx(ii,jj,kk) - sxx(ii-1,jj,kk)) &
                          + 3 * (sxy(ii,jj,kk) - sxy(ii,jj-1,kk))
        end do
      end do
    end do
    !$omp target teams distribute parallel do simd collapse(3) &
    !$omp   map(to: sxx, sxy) map(tofrom: vx)
    do kk = 2, nz
      do jj = 2, ny
        do ii = 2, nx
          vx(ii,jj,kk) = vx(ii,jj,kk) &
                         + 2 * (sxx(ii,jj,kk) - sxx(ii-1,jj,kk)) &
                         + 3 * (sxy(ii,jj,kk) - sxy(ii,jj-1,kk))
        end do
      end do
    end do
    if (any (vx /= vxh)) stop 4
  end subroutine
end module

program main
  use simt_collapse_2_m
  implicit none
  integer :: s
  integer, parameter :: ns(10) = [5, 5, 3, 7, 2, 100, 1, 2, 0, 10]
  integer, parameter :: ms(10) = [70, 3, 64, 65, 200, 1, 1, 3, 10, 0]
  integer, parameter :: sm(5) = [1, 5, 64, 65, 513]
  integer, parameter :: sn(5) = [1, 70, 64, 129, 257]
  integer, parameter :: xs(5) = [2, 5, 66, 65, 130]
  integer, parameter :: ys(5) = [2, 4, 3, 65, 41]
  integer, parameter :: zs(5) = [2, 70, 5, 9, 17]
  do s = 1, 10
    n = ns(s); m = ms(s)
    !$omp target update to(n, m)
    call c_int
    call c_kind
    call c_c3
    call nc_mapped
    call c_mapped
  end do
  do s = 1, 5
    call swim (sm(s), sn(s))
    call seismic (xs(s), ys(s), zs(s))
  end do
end program

! { dg-final { scan-offload-tree-dump-times "GOMP_SIMT_ENTER" 7 "optimized" { target { { offload_target_amdgcn || offload_target_nvptx } && lp64 } } } }
