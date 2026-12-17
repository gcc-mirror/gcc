! { dg-do compile }

! Test parse/resolve errors for OpenMP map modifiers and map-types.

subroutine test_map_errors ()
  implicit none
  integer :: x

  !$omp target map(self, self, to: x) ! { dg-error "too many 'self' modifiers" }
  block; end block

  !$omp target map(delete: x) ! { dg-error "TARGET with map-type other than TO, FROM, TOFROM, STORAGE, or ALLOC on MAP clause" }
  block; end block

  !$omp target data map(delete: x) ! { dg-error "TARGET DATA with map-type other than TO, FROM, TOFROM, STORAGE, or ALLOC on MAP clause" }
  block; end block

  !$omp target enter data map(release: x) ! { dg-error "TARGET ENTER DATA with map-type other than TO, TOFROM, ALLOC, or STORAGE on MAP clause" }
  !$omp target enter data map(delete: x) ! { dg-error "TARGET ENTER DATA with map-type other than TO, TOFROM, ALLOC, or STORAGE on MAP clause" }

  !$omp target exit data map(alloc: x) ! { dg-error "TARGET EXIT DATA with map-type other than FROM, TOFROM, STORAGE, RELEASE, or DELETE on MAP clause" }
end subroutine test_map_errors
