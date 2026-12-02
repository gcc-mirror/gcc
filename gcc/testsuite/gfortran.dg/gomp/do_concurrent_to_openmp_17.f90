! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -Wdo-concurrent-to-openmp" }
!
! PR 128590

subroutine static_local (b, n)
  integer :: n, i
  integer :: b(n)
  do concurrent (i = 1:n)
    block ! { dg-warning "Variable with static storage in the BLOCK construct at .1. keeps DO CONCURRENT serial" }
      integer :: t
      data t /3/
      b(i) = t
    end block
  end do
end subroutine static_local

subroutine label_assign (b, n)
  integer :: n, i, k
  integer :: b(n)
  do concurrent (i = 1:n)
    assign 10 to k ! { dg-warning "ASSIGN statement at .1. keeps DO CONCURRENT serial" }
    ! { dg-warning "Deleted feature: ASSIGN" "" { target *-*-* } .-1 }
    goto k (10) ! { dg-warning "Deleted feature: Assigned GOTO" }
10  b(i) = 1
  end do
end subroutine label_assign

subroutine reduce_char (w, c)
  character(len=3) :: w(5), c
  integer :: i
  do concurrent (i = 1:5) reduce(max:c) ! { dg-warning "SHARED or REDUCE locality spec cannot appear in an OpenMP clause" }
    c = max (c, w(i))
  end do
end subroutine reduce_char

subroutine common_member (a, b, n)
  integer :: n, i, t
  integer :: a(n), b(n)
  common /c/ t
  do concurrent (i = 1:n) ! { dg-warning "defines 't', which cannot be given a private copy" }
    t = a(i)
    b(i) = t
  end do
end subroutine common_member
