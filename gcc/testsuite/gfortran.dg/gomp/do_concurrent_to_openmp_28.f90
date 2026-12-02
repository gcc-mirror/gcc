! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fcray-pointer -Wdo-concurrent-to-openmp -fdump-tree-original" }
!
! PR 128590

module m
  type st
    integer :: u(1000)
  end type
end module m

subroutine parts_outer_assoc (a, b, n)
  integer :: n, i
  integer :: a(n + 1), b(n)
  associate (x => a)
    do concurrent (i = 1:n)
      a(i) = i
      x(i + 1) = -1 ! { dg-warning "Definition of 'x' at .1., which another iteration may also define" }
      b(i) = a(i)
    end do
  end associate
end subroutine parts_outer_assoc

subroutine parts_section_assoc (a, b, n)
  integer :: n, i
  integer :: a(n + 1), b(n)
  associate (x => a(2:))
    do concurrent (i = 1:n)
      a(i) = i
      x(i) = -1 ! { dg-warning "Definition of 'x' at .1., which another iteration may also define" }
      b(i) = a(i)
    end do
  end associate
end subroutine parts_section_assoc

subroutine parts_cray (a, b, n)
  integer :: n, i
  integer :: a(n + 1), b(n), qa(n + 1)
  pointer (ppa, qa)
  ppa = loc (a)
  do concurrent (i = 1:n)
    a(i) = i
    qa(i + 1) = -1 ! { dg-warning "Definition of 'qa' at .1., which another iteration may also define" }
    b(i) = a(i)
  end do
end subroutine parts_cray

subroutine shared_cray (a, b, n)
  integer :: n, i
  integer :: a(n + 1), b(n), qa(n + 1)
  pointer (ppa, qa)
  ppa = loc (a)
  do concurrent (i = 1:n)
    a(i) = i
    a(i + 1) = -1 ! { dg-warning "Definition of 'a' at .1., which another iteration may also define" }
    b(i) = qa(i)
  end do
end subroutine shared_cray

subroutine own_assoc (a, n)
  integer :: n, i
  integer :: a(n)
  associate (x => a)
    do concurrent (i = 1:n)
      x(i) = i
    end do
  end associate
end subroutine own_assoc

subroutine own_assoc_readback (a, b, n)
  integer :: n, i
  integer :: a(n), b(n)
  associate (x => a)
    do concurrent (i = 1:n)
      a(i) = i
      b(i) = x(i)
    end do
  end associate
end subroutine own_assoc_readback

subroutine own_assoc_component (s, n)
  use m
  integer :: n, i
  type(st) :: s
  associate (u => s%u)
    do concurrent (i = 1:n)
      u(i) = i
    end do
  end associate
end subroutine own_assoc_component

! { dg-final { scan-tree-dump-times "#pragma omp parallel" 3 "original" } }
