! { dg-do compile }
! { dg-additional-options "-std=f2008" }
!
! PR fortran/129272 - MOVE_ALLOC and optional arguments STAT, ERRMSG

subroutine pr129272
  implicit none
  integer, allocatable :: from(:), to(:)
  integer       :: status
  character(80) :: err_msg
  allocate (from(20))
  call move_alloc (from, to, status)         ! { dg-error "Fortran 2018: STAT= or ERRMSG= argument" }
  call move_alloc (from, to, errmsg=err_msg) ! { dg-error "Fortran 2018: STAT= or ERRMSG= argument" }
  deallocate (to)
end subroutine
