! { dg-do run }
!
! PR 125012
!
program p
   implicit none
   integer :: i, n = 0, k_sum = 0

   do i = 1, 2
      associate (a => f(i))
         k_sum = k_sum + a%k   ! Component ref of type t, hidden in function 'f'.
         n = n + len ('Llanfairpwllgwyngyllgogerychwyrndrobwllllantysiliogogogoch')
     end associate
   enddo
   if (k_sum /= 3) error stop 1
   if (n .ne. 116) error stop 2
contains
   function f(i) result(r)
      integer, intent(in) :: i
      type t
        integer :: k
      end type
      type(t) :: r
      r%k = i
   end function
end program
