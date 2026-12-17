! This one failed before with a bogus:
!   Warning: The specification of modifiers without comma separators for the ‘map’ clause at (1) has been deprecated since OpenMP 5.2
integer :: self, self_x, always, always_x
!$omp target map(self)
block; end block
!$omp target map(self_x)
block; end block
!$omp target map(always)
block; end block
!$omp target map(always_x)
block; end block
!$omp target map(always self to: self) ! { dg-warning "24: The specification of modifiers without comma separators for the 'map' clause at .1. has been deprecated since OpenMP 5.2 \\\[-Wdeprecated-openmp\\\]" }
block; end block
! { dg-bogus "sorry, unimplemented: 'self' modifier" "" { xfail *-*-* } .-2 }
end
