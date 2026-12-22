! { dg-additional-options "-fdump-tree-original" }
implicit none
type t
  integer :: int_comp
end type t
!$omp declare mapper(foo : t :: s) map(always, tofrom: s)
!$omp declare mapper(t :: s) map(always, tofrom: s%int_comp)

type t2
 integer :: q
end type t2

type(t) :: var, varA, varB, varC
type(t2) :: varA2, varB2
integer :: ii

!$omp target enter data map(mapper(foo), tofrom: ii)
! { dg-warning "User-defined mapper 'foo' does not affect list item of type 'INTEGER\\(4\\)' at .1., using the predefined default mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-1 }

!$omp target exit data map(mapper(default), tofrom: ii)  ! OK, using default mapper

!$omp target enter data map(mapper(foo), tofrom: var%int_comp)
! { dg-warning "User-defined mapper 'foo' does not affect list item of type 'INTEGER\\(4\\)' at .1., using the predefined default mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-1 }
!$omp target exit data map(mapper(default), tofrom: var%int_comp)  ! OK, using default mapper

!$omp target enter data map(mapper(bar), tofrom: varC)
! { dg-warning "User-defined mapper 'bar' not found for type 'TYPE\\(t\\)' at .1., using the user-defined 'default' mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-1 }

!$omp target enter data map(mapper(foo), tofrom: varA, varA2, varB, varB2, ii)
! { dg-warning "56: User-defined mapper 'foo' not found for type 'TYPE\\(t2\\)' at .1., using the predefined default mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-1 }
! { dg-warning "69: User-defined mapper 'foo' not found for type 'TYPE\\(t2\\)' at .1., using the predefined default mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-2 }
! { dg-warning "76: User-defined mapper 'foo' does not affect list item of type 'INTEGER\\(4\\)' at .1., using the predefined default mapper instead \\\[-Wopenmp\\\]" "" { target *-*-* } .-3 }

!$omp target exit data map(mapper(default), tofrom: varA, varA2, varB, varB2, ii)
!$omp target exit data map(tofrom: varA, varA2, varB, varB2, ii)
end

! no 'always' = predefined mapper
! 'always' = user-defined mapper for type 't'
!  with: all of 's' for 'default' and only 's%int_comp' for 'foo'

! integer -> predefined mapper
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:ii\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(from:ii\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(to:var.int_comp\\)" "original" } }
! { dg-final { scan-tree-dump "#pragma omp target exit data map\\(from:var.int_comp\\)" "original" } }

! 'bar' -> not found -> user-defined 'default' mapper for type(t)
! { dg-final { scan-tree-dump "#pragma omp target enter data map\\(always,to:varc.int_comp\\)" "original" } }

! 'foo' -> user-defined 'foo' mapper for type(t), only
! { dg-final { scan-tree-dump-times "#pragma omp target enter data map\\(always,to:vara\\) map\\(to:vara2\\) map\\(always,to:varb\\) map\\(to:varb2\\) map\\(to:ii\\)" 1 "original" } }

! default mapper, either predefined or for type(t) te user-defined 'foo' mapper
! { dg-final { scan-tree-dump-times "#pragma omp target exit data map\\(always,from:vara.int_comp\\) map\\(from:vara2\\) map\\(always,from:varb.int_comp\\) map\\(from:varb2\\) map\\(from:ii\\)" 2 "original" } }
