! { dg-do run }
!
! PR 129678

module m
  implicit none
  type :: pdt(n)
    integer, len :: n
    integer :: v(n)
    real :: r(2, n)
  end type
  integer, allocatable :: a(:), b(:,:)
  character(3), allocatable :: s(:)
contains
  ! Leave nonzero values where pdt_comps keeps its locals.
  subroutine fill
    integer(8) :: junk(4096)
    junk = 977
    call keep (junk)
  end subroutine
  subroutine keep (j)
    integer(8) :: j(:)
    if (j(1) == -1) print *, j(2)
  end subroutine
  subroutine pdt_comps
    type(pdt(3)) :: t
    type(pdt(:)), allocatable :: u
    real, parameter :: r(2,3) = reshape ([1., 2., 3., 4., 5., 6.], [2, 3])
    integer(8), allocatable :: junk(:)
    allocate (junk(1000))
    junk = 977
    deallocate (junk)
    t%v = [7, 8, 9]
    t%r = r
    call ti (t%v, [7, 8, 9], 5)
    call tr2 (t%r, r, 6)
    allocate (pdt(3) :: u)
    u%v = [10, 11, 12]
    call ti (u%v(2:), [11, 12], 7)
  end subroutine
  subroutine ti (x, ref, code)
    integer, target :: x(:)
    integer, intent(in) :: ref(:), code
    integer, pointer :: p(:)
    p => x
    if (any (x /= ref)) stop code
    if (any (p /= ref)) stop code + 100
  end subroutine
  subroutine ti2 (x, ref, code)
    integer, target :: x(:,:)
    integer, intent(in) :: ref(:,:), code
    if (any (x /= ref)) stop code
  end subroutine
  subroutine tr2 (x, ref, code)
    real, target :: x(:,:)
    real, intent(in) :: ref(:,:)
    integer, intent(in) :: code
    if (any (x /= ref)) stop code
  end subroutine
  subroutine tc (x, ref, code)
    character(*), target :: x(:)
    character(*), intent(in) :: ref(:)
    integer, intent(in) :: code
    if (any (x /= ref)) stop code
  end subroutine
end module

program main
  use m
  implicit none
  integer :: k(6) = [1, 2, 3, 4, 5, 6]
  character(3) :: c(3) = ['abc', 'def', 'ghi']

  ! Allocated by the library on assignment.
  a = pack (k, k > 2)
  call ti (a, [3, 4, 5, 6], 1)
  b = reshape (k, [2, 3])
  call ti2 (b, reshape (k, [2, 3]), 2)
  a = cshift (k, 2)
  call ti (a, [3, 4, 5, 6, 1, 2], 3)
  s = pack (c, c /= 'def')
  call tc (s, ['abc', 'ghi'], 4)

  ! PDT array components.
  call fill
  call pdt_comps
end program
