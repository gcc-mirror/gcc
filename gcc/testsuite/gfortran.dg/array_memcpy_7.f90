! { dg-do run }
! { dg-additional-options "-fdump-tree-original" }
program memain
  integer, dimension(4,3) :: a
  a = 0
  a(2:3,2) = [1,2]
  if (any(reshape(a,[size(a)]) /= [0,0,0,0,0,1,2,0,0,0,0,0])) stop 1
end program memain
! { dg-final { scan-tree-dump-times "__builtin_memcpy" 1 "original" } }

