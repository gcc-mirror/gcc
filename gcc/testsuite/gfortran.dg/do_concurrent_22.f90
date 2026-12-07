! { dg-do compile }
! { dg-options "-fcoarray=single" }
!
! PR 129375

program p
  implicit none
  integer :: c[*], d(4)[*], i
  c = 0
  d = 0
  do concurrent (i = 1:100) reduce(+:c, d)
    c = c + i
    d(mod (i, 4) + 1) = d(mod (i, 4) + 1) + i
  end do
  do concurrent (i = 1:4) shared(c)
    d(i) = c
  end do
  do concurrent (i = 1:4) local(c) ! { dg-error "Coarray not permitted for 'c' in LOCAL locality-spec" }
    c = i
  end do
  do concurrent (i = 1:4) reduce(+:c[1]) ! { dg-error "Expected variable name in REDUCE locality spec" }
    c = c + i
  end do
end program
