! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  implicit none
contains
  pure subroutine in_pure (a, n)
    integer, intent(in) :: n
    real, intent(inout) :: a(n)
    integer :: i
    do concurrent (i = 1:n)
      block
        real :: t
        t = a(i)
        associate (s => 2.0 * t)
          a(i) = s
        end associate
      end block
    end do
    do concurrent (i = 1:n)
      if (a(i) < 0.0) goto 10
      a(i) = sqrt (a(i))
10    continue
    end do
  end subroutine in_pure

  elemental real function in_elemental (x)
    real, intent(in) :: x
    real :: v(4)
    integer :: i
    do concurrent (i = 1:4)
      v(i) = x * i
    end do
    in_elemental = sum (v)
  end function in_elemental
end module m

! { dg-final { scan-tree-dump-times "if \\(OMP_TARGET_DEVICE_MATCHES <0, host\\)> != 0\\)" 3 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp target" 3 "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 6 "original" } }
