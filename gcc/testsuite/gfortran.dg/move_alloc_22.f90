! { dg-do compile }
! { dg-additional-options "-std=f2018" }
!
! PR fortran/129272 - MOVE_ALLOC and optional arguments STAT, ERRMSG

subroutine pr129272
  implicit none
  integer, allocatable :: from(:), to(:)
  integer       :: status
  character(80) :: err_msg
  allocate (from(20))
  call move_alloc (from, to, status)
  call move_alloc (from, to, status, err_msg)
  call move_alloc (from, to, status, errmsg=err_msg)
  call move_alloc (from, to, stat=status)
  call move_alloc (from, to, stat=status, errmsg=err_msg)
  call move_alloc (from, to, errmsg=err_msg)
  call move_alloc (from, to, errmsg=err_msg, stat=status)
  deallocate (to)
end subroutine
