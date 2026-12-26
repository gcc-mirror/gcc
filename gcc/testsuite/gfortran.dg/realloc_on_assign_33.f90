! { dg-do run }
!
! PR fortran/129882
! Check that the reallocation on assignment doesn't happen, if the dynamic type
! and shape remain the same.

program prog
   implicit none
   integer, parameter :: n = 5
   type :: t1
      integer :: c1
   end type
   type, extends(t1) :: t2
      integer :: c2
   end type
   type :: wrapper
      class(t1), allocatable :: ac(:)
   end type
   class(t1), allocatable, target :: a(:)
   class(t1), pointer :: p(:)
   type(wrapper), target :: w
   integer :: fails_count = 0, i
   a = [ (t2(3*i+2, i), i=1,n) ]
   p => a
   a = reshape([ (t2(2*i*i+1, i*i), i=1,n) ], shape(p))
   call check_ints(p%c1, [3, 9, 19, 33, 51], 1)
   select type (p)
   type is (t2)
      call check_ints(p%c2, [1, 4, 9, 16, 25], 2)
   class default
      error stop 30
   end select
   w%ac = [ (t2(3*i+2, i), i=1,n) ]
   p => w%ac
   w%ac = reshape([ (t2(3*i*i+2, i*i+1), i=1,n) ], shape(p))
   call check_ints(p%c1, [5, 14, 29, 50, 77], 4)
   select type (p)
   type is (t2)
      call check_ints(p%c2, [2, 5, 10, 17, 26], 5)
   class default
      error stop 60
   end select
   if (fails_count /= 0) error stop fails_count
contains
   subroutine check_ints(x, y, e)
      integer, target, intent(in), dimension(:) :: x, y
      integer, value :: e
      call check_int(size(x,dim=1), size(y,dim=1), e*10+9)
      do i=1,size(y,dim=1)
         call check_int(x(i), y(i), e*10+i)
      end do
   end subroutine
   subroutine check_int(x, y, e)
      integer, value :: x, y, e
      if (x /= y) then
         print *, e, "FAIL", x, y
         fails_count = fails_count + 1
      end if
   end subroutine
end program
