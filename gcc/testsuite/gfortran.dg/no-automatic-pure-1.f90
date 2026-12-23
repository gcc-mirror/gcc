! { dg-do compile }
! { dg-options "-fno-automatic -fdump-tree-original" }
!
! PR 129373

module m
  implicit none
contains
  pure integer function pf (n)
    integer, intent(in) :: n
    integer :: i, a(4)
    integer, allocatable :: b(:)
    character(len=:), allocatable :: s
    i = n
    a = n
    allocate (b(n))
    b = 1
    s = repeat ('y', n)
    block
      integer :: k
      k = sum (b)
      pf = i + a(1) + k + len (s)
    end block
  end function
  elemental integer function ef (n)
    integer, intent(in) :: n
    integer :: j, e1, e2
    equivalence (e1, e2)
    j = 2 * n
    e1 = j
    ef = e2
  end function
  impure elemental integer function cnt (n)
    integer, intent(in) :: n
    integer :: c
    if (n == 0) c = 0
    c = c + 1
    cnt = c
  end function
  integer function keep (n)
    integer, intent(in) :: n
    integer :: v
    if (n == 0) v = 0
    v = v + 1
    keep = v
  end function
end module

! { dg-final { scan-tree-dump-times "static integer\\(kind=4\\) \[cv\];" 2 "original" } }
! { dg-final { scan-tree-dump-not "static integer\\(kind=4\\) \[aijk\]" "original" } }
! { dg-final { scan-tree-dump-not "static union" "original" } }
! { dg-final { scan-tree-dump-not "static struct array01_integer\\(kind=4\\) b;" "original" } }
! { dg-final { scan-tree-dump-not "static integer\\(kind=\[48\]\\) _F.s;" "original" } }
