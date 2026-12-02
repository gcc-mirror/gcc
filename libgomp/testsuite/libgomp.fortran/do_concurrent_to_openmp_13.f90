! { dg-do run }
! { dg-additional-options "-fdo-concurrent-to-openmp=device" }
!
! PR 128590

module work_m
  implicit none
contains
  pure integer function inc (k)
    !$omp declare target
    integer, intent(in) :: k
    inc = k + 1
  end function

  subroutine add_index (a)
    integer :: a(:)
    integer :: i
    do concurrent (i = 1:size (a))
      a(i) = a(i) + i
    end do
  end subroutine

  subroutine set_inc (a)
    integer :: a(:)
    integer :: i
    do concurrent (i = 1:size (a))
      a(i) = inc (i)
    end do
  end subroutine
end module

program p
  use work_m
  implicit none
  integer :: a(1000), b(1000), i
  a = 0
  b = 0
  !$omp target map(tofrom: a, b)
  call add_index (a)
  call set_inc (b)
  !$omp end target
  if (any (a /= [(i, i = 1, 1000)])) stop 1
  if (any (b /= [(i + 1, i = 1, 1000)])) stop 2
  call add_index (a)
  call set_inc (b)
  if (any (a /= [(2 * i, i = 1, 1000)])) stop 3
  if (any (b /= [(i + 1, i = 1, 1000)])) stop 4
end program
