! { dg-do run }
! { dg-options "-fdec -O2" }
!
! PR fortran/129363 - test legacy passing Hollerith to character dummy

      program legacy
      call foo ('HERMAN')
      call foo (6HHERMAN)
      call bla
      end

      subroutine foo (x)
      character*(*) x
!     print *, len(x)
      if (len(x) < 6 .or. len(x) > 8) stop 1
      end

! Verify that TRANSFER does not regress
      subroutine bla
      integer n, i1, i2, i3, i4
      n = 6
      i1 = size (transfer ('HERMAN',['a'],n))
      i2 = size (transfer ('HERMAN',['a']))
      i3 = size (transfer (6HHERMAN,['a'],n))
      i4 = size (transfer (6HHERMAN,['a']))
      if (i1 /= n) stop 1
      if (i2 /= 6) stop 2
      if (i3 /= n) stop 3
      if (i4 <  n .or. i4 > 8) stop 4
      end
