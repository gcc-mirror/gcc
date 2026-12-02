! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fcray-pointer -fdump-tree-original" }
!
! PR 128590

subroutine outer_assoc (b, n)
  integer :: n, i, t
  integer :: b(n)
  associate (a => t)
    do concurrent (i = 1:n)
      t = i
      b(i) = a
    end do
  end associate
end subroutine outer_assoc

subroutine nested_assoc (b, n)
  integer :: n, i, t
  integer :: b(n)
  associate (a => t)
    associate (aa => a)
      do concurrent (i = 1:n)
        t = i
        b(i) = aa
      end do
    end associate
  end associate
end subroutine nested_assoc

subroutine target_ptr (b, n)
  integer :: n, i
  integer :: b(n)
  integer, target :: t
  integer, pointer :: p
  p => t
  do concurrent (i = 1:n)
    t = i
    b(i) = p
  end do
end subroutine target_ptr

subroutine target_index (a, b, n)
  integer :: n, i
  integer :: a(n), b(n)
  integer, target :: k
  integer, pointer :: pk
  pk => k
  do concurrent (i = 1:n)
    k = i
    a(k) = i
    b(i) = pk
  end do
end subroutine target_index

subroutine cray (b, n)
  integer :: n, i, t, q
  integer :: b(n)
  pointer (pp, q)
  pp = loc (t)
  do concurrent (i = 1:n)
    t = i
    b(i) = q
  end do
end subroutine cray

subroutine control (b, n)
  integer :: n, i, t, c
  integer :: b(n)
  c = 1
  associate (a => c)
    do concurrent (i = 1:n)
      t = i
      b(i) = t + a
    end do
  end associate
end subroutine control

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 1 "original" } }
