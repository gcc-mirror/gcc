! { dg-do run { target i?86-*-* x86_64-*-* } }
! { dg-skip-if "BSD REAL(10)" { *-*-freebsd* *-*-dragonfly* } }
! { dg-additional-options "-O2 -w" }
! { dg-require-effective-target fortran_real_16 }
! { dg-add-options ieee }
!
! PR fortran/129729

subroutine kind10
  implicit none
#ifdef __GFC_REAL_10__
  real(10), parameter :: a1    = real(z'00000000000000000001',10)
  real(10)            :: a2    = real(z'00000000000000000001',10)
  real(10), parameter :: b1(1) = [ real(10) :: z'00000000000000000001' ]
  real(10)            :: b2(1) = [ real(10) :: z'00000000000000000001' ]
  real(10)   :: x0, x1, x2(1), y0, y1
  integer(1) :: m(10)
  character(20) :: s1
  data x0 / z'00018000000000000000' /
  data x1 / z'00000000000000000001' /
  data x2 / z'00000000000000000001' /
  equivalence (x0,m(1))
  write(s1,'(z20.20)') a1
  print '(a)', s1
  if (s1 /= '00000000000000000001') then
     print '(z20.20)', a1
     print '(z20.20)', a2
     print '(z20.20)', b1
     print '(z20.20)', b2
     print '(z20.20)', x1
     print '(z20.20)', x2
     stop 10
  end if
  if (a1 == 0  .or. x1 == 0)  stop 11
  if (a2 /= a1 .or. x1 /= a1) stop 12
  if (x0 /= tiny (0._10))     stop 13
  x0 = real (z'0',10)
  if (x0 /= 0) then
     print '(z20.20)', x0
     stop 14
  end if
  x0 = real (z'1',10)
  if (count (m == 1) /= 1) then
     print '(z20.20)', x0
     print '(10z2.2)', m(10:1:-1) ! Little endian!
     stop 15
  end if
  ! Pseudo-denormal, may fail in encode_ieee_extended:
  x0 = real(z'00008000000000000000',10)
  if (x0 /= tiny (0._10)) then
     print *, "Conversion of non-canonical value failed; result is:"
     print '(10z2.2,4x,g0)', m(10:1:-1), x0 ! Little endian!
  end if
#endif
end

subroutine kind16
  implicit none
#ifdef __GFC_REAL_16__
  real(16), parameter :: a1    = real(z'1',16)
  real(16)            :: a2    = real(z'1',16)
  real(16), parameter :: b1(1) = [ real(16) :: z'1' ]
  real(16)            :: b2(1) = [ real(16) :: z'1' ]
  real(16) :: x0, x1, x2(1)
  integer(1) :: m(16)
  character(32) :: s1
  data x0 / z'0' /
  data x1 / z'1' /
  data x2 / z'1' /
  equivalence (x0,m(1))
  write(s1,'(z32.32)') a1
  print '(a)', s1
  if (s1 /= '00000000000000000000000000000001') then
     print '(z32.32)', a1
     print '(z32.32)', a2
     print '(z32.32)', b1
     print '(z32.32)', b2
     print '(z32.32)', x1
     print '(z32.32)', x2
     stop 20
  end if
  if (a1 == 0  .or. x1 == 0)  stop 21
  if (a2 /= a1 .or. x1 /= a1) stop 22
  if (x0 /= 0               ) stop 23
  x0 = real (z'0',16)
  if (x0 /= 0) then
     print '(z32.32)', x0
     print '(16z2.2)', m(16:1:-1) ! Little endian!
     stop 24
  end if
  x0 = real (z'1',16)
  if (count (m == 1) /= 1) then
     print '(z32.32)', x0
     print '(16z2.2)', m(16:1:-1) ! Little endian!
     stop 25
  end if
#endif
end

call kind10
call kind16
end
