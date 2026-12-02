! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
!
! PR 128590

module m
  integer :: tp = 0
  !$omp threadprivate (tp)
end module m

subroutine reduce_char (w, c)
  character(len=3) :: w(5), c
  integer :: i
  do concurrent (i = 1:5) reduce(max:c)
    c = max (c, w(i))
  end do
end subroutine reduce_char

subroutine reduce_pointer (a, q)
  integer :: a(100), i
  integer, pointer :: q
  do concurrent (i = 1:100) reduce(+:q)
    q = q + a(i)
  end do
end subroutine reduce_pointer

subroutine reduce_threadprivate (a)
  use m
  integer :: a(100), i
  do concurrent (i = 1:100) reduce(+:tp)
    tp = tp + a(i)
  end do
end subroutine reduce_threadprivate

subroutine associate_name (a, t)
  integer :: a(100), i, t
  associate (u => t)
    do concurrent (i = 1:100) reduce(+:u)
      u = u + a(i)
    end do
    do concurrent (i = 1:100) shared(u)
      a(i) = a(i) + u
    end do
  end associate
end subroutine associate_name

! { dg-final { scan-tree-dump-not "#pragma omp parallel" "original" } }
