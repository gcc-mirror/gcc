! { dg-do compile }
! { dg-options "-fdec" }
!
! Uncovered in fixing PR fortran/58793
!
! Contributed by Tobias Burnus  <burnus@gcc.gnu.org>
!
! Previously barfed on the hollerith argument, now it is rejected
!
program test
  logical l
  call up("abc", l)
  if (l) STOP 1
  call up(3habc, l) ! { dg-error "not supported as actual argument to polymorphic dummy" }
  if (.not. l) STOP 2
contains
  subroutine up(x, l)
    class(*) :: x
    logical l
    select type(x)
     type is (character(*))
      l = .false.
     class default
      l = .true.
    end select
  end subroutine
end program test
