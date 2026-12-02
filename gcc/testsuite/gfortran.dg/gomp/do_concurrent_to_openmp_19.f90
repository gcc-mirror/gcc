! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=device -fdump-tree-original" }
!
! PR 128590

module m
  type u
    integer :: k = 7
  end type
contains
  pure subroutine block_locals (n, b)
    integer, intent(in) :: n
    integer, intent(out) :: b(n)
    integer :: i
    do concurrent (i = 1:n)
      block
        type(u) :: w
        character(len=n) :: c
        c = repeat ('a', n)
        b(i) = w%k + len_trim (c)
      end block
    end do
  end subroutine

  pure subroutine assoc_expr (c, b)
    character(len=*), intent(in) :: c
    integer, intent(out) :: b(:)
    integer :: i
    do concurrent (i = 1:size (b))
      associate (s => c(1:mod (i, 3) + 1) // 'x')
        b(i) = kind (s)
      end associate
    end do
  end subroutine
end module m

! Each construct is translated for the device and for the host.
! { dg-final { scan-tree-dump-times "#pragma omp target" 2 "original" } }
