! { dg-do compile }
! { dg-additional-options "-fopenacc" }
!
! PR 129002

subroutine s1 (str)
  character(*) :: str
  associate (ch => str)
    !$omp target data map(to: ch)
    if (ch(1:1) == 'x') print *, 'x'
    !$omp end target data
  end associate
end subroutine
subroutine s2 (str)
  character(*) :: str
  associate (ch => str)
    !$acc data copy(ch)
    if (ch(1:1) == 'x') print *, 'x'
    !$acc end data
  end associate
end subroutine
subroutine s3 (str)
  character(*) :: str
  integer :: n
  associate (ch => str)
    !$omp target defaultmap(firstprivate: aggregate) map(from: n)
    n = len (ch)
    !$omp end target
  end associate
end subroutine
subroutine s4 (u)
  class(*) :: u
  integer :: n
  select type (ch => u)
  type is (character(*))
    !$omp target data map(to: ch)
    if (ch(1:1) == 'x') print *, 'x'
    !$omp end target data
  end select
end subroutine
subroutine s5 (str)
  character(:), allocatable :: str
  associate (ch => str)
    !$omp target data map(to: ch)
    if (ch(1:1) == 'x') print *, 'x'
    !$omp end target data
  end associate
end subroutine
