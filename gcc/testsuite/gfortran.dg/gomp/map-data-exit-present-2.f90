! { dg-do compile }

! Test 'sorry' diagnostics for not-yet-implemented OpenMP map modifiers.

subroutine test_map_sorry ()
  implicit none
  integer :: x

  !$omp target map(self, to: x) ! { dg-message "sorry, unimplemented: 'self' modifier" }
  !$omp end target

  !$omp target exit data map(present, from: x) ! { dg-message "sorry, unimplemented: 'present' modifier on map-exiting constructs" }
  !$omp target exit data map(always, present, from: x) ! { dg-message "sorry, unimplemented: 'present' modifier on map-exiting constructs" }
  !$omp target exit data map(present, release: x) ! { dg-message "sorry, unimplemented: 'present' modifier on map-exiting constructs" }
  !$omp target exit data map(present, storage: x) ! { dg-message "sorry, unimplemented: 'present' modifier on map-exiting constructs" }
  !$omp target exit data map(present, delete: x) ! { dg-message "sorry, unimplemented: 'present' modifier on map-exiting constructs" }
end subroutine test_map_sorry
