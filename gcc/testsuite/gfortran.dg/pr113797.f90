! { dg-do compile }
! { dg-options "-O2 -Wuninitialized -fdump-tree-original" }
!
! PR fortran/113797
! The length of a deferred-length function result is returned through a
! temporary of the caller.  It must be automatic, since a static one is
! shared by the threads that run the call, and set before it is used.

module m
  implicit none
contains
  function word (k) result (s)
    integer, intent(in) :: k
    character(len=:), allocatable :: s
    s = repeat ('x', k)
  end function word

  subroutine check (k, out)
    integer, intent(in) :: k
    character(len=8), intent(out) :: out
    out = word (k) // 'y'
  end subroutine check
end module m

! { dg-final { scan-tree-dump-not "static integer\\(kind=\[48\]\\) slen" "original" } }
