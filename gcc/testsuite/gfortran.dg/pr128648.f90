! PR tree-optimization/128648
! { dg-do run }
! { dg-options "-O3 -ffast-math -floop-interchange -fno-move-loop-stores" }

subroutine mat_times_vec (y, x, a, axp, ayp, azp, axm, aym, azm, nb, nx, ny, nz)
  implicit none
  integer :: nb, nx, ny, nz, i, j, k, m, l, im1, ip1, jm1, jp1, km1, kp1
  real(8) :: y(nb,nx,ny,nz), x(nb,nx,ny,nz), tem
  real(8), dimension(nb,nb,nx,ny,nz) :: a, axp, ayp, azp, axm, aym, azm

  do k = 1, nz
    km1 = mod (k + nz - 2, nz) + 1
    kp1 = mod (k, nz) + 1
    do j = 1, ny
      jm1 = mod (j + ny - 2, ny) + 1
      jp1 = mod (j, ny) + 1
      do i = 1, nx
        im1 = mod (i + nx - 2, nx) + 1
        ip1 = mod (i, nx) + 1
        do l = 1, nb
          tem = 0.0
          do m = 1, nb
            tem = tem + a(l,m,i,j,k) * x(m,i,j,k) &
                  + axp(l,m,i,j,k) * x(m,ip1,j,k) &
                  + ayp(l,m,i,j,k) * x(m,i,jp1,k) &
                  + azp(l,m,i,j,k) * x(m,i,j,kp1) &
                  + axm(l,m,i,j,k) * x(m,im1,j,k) &
                  + aym(l,m,i,j,k) * x(m,i,jm1,k) &
                  + azm(l,m,i,j,k) * x(m,i,j,km1)
          end do
          y(1,i,j,k) = tem
        end do
      end do
    end do
  end do
end subroutine

program main
  implicit none
  integer, parameter :: nb = 6, n = 3
  real(8) :: y(nb,n,n,n), x(nb,n,n,n), e
  real(8), dimension(nb,nb,n,n,n) :: a, axp, ayp, azp, axm, aym, azm
  integer :: i, j, k, m, l

  do k = 1, n
    do j = 1, n
      do i = 1, n
        do m = 1, nb
          x(m,i,j,k) = mod (m + 2 * i + 3 * j + 5 * k, 5)
          do l = 1, nb
            a(l,m,i,j,k) = mod (l + m + i, 7)
            axp(l,m,i,j,k) = mod (l * m + j, 5)
            ayp(l,m,i,j,k) = mod (l + 2 * m + k, 3)
            azp(l,m,i,j,k) = mod (3 * l + m, 4)
            axm(l,m,i,j,k) = mod (l + i * j, 6)
            aym(l,m,i,j,k) = mod (m + j * k, 5)
            azm(l,m,i,j,k) = mod (l * i + m * k, 7)
          end do
        end do
      end do
    end do
  end do
  y = 0
  call mat_times_vec (y, x, a, axp, ayp, azp, axm, aym, azm, nb, n, n, n)
  do k = 1, n
    do j = 1, n
      do i = 1, n
        e = 0
        do m = 1, nb
          e = e + a(nb,m,i,j,k) * x(m,i,j,k) &
              + axp(nb,m,i,j,k) * x(m,mod (i, n) + 1,j,k) &
              + ayp(nb,m,i,j,k) * x(m,i,mod (j, n) + 1,k) &
              + azp(nb,m,i,j,k) * x(m,i,j,mod (k, n) + 1) &
              + axm(nb,m,i,j,k) * x(m,mod (i + n - 2, n) + 1,j,k) &
              + aym(nb,m,i,j,k) * x(m,i,mod (j + n - 2, n) + 1,k) &
              + azm(nb,m,i,j,k) * x(m,i,j,mod (k + n - 2, n) + 1)
        end do
        if (y(1,i,j,k) /= e) stop 1
      end do
    end do
  end do
end program
