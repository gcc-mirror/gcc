! { dg-do compile }
! { dg-additional-options "-fdo-concurrent-to-openmp=host -fdump-tree-original" }
! PR 128590
!
! SHARED and REDUCE locality specs become OpenMP data-sharing clauses.
! LOCAL and LOCAL_INIT variables are declared inside the loop body, so
! they need no clause.

subroutine reductions (a, n, s, p, rmax, rmin, iacc, iand_acc, ieor_acc, &
		       lall, lany, leqv, lneqv)
  integer :: n, i, iacc, iand_acc, ieor_acc
  real :: a(n), s, p, rmax, rmin
  logical :: lall, lany, leqv, lneqv

  do concurrent (i = 1:n) reduce(+:s) reduce(*:p)
     s = s + a(i)
     p = p * a(i)
  end do
  do concurrent (i = 1:n) reduce(max:rmax) reduce(min:rmin)
     rmax = max (rmax, a(i))
     rmin = min (a(i), rmin)
  end do
  do concurrent (i = 1:n) reduce(ior:iacc) reduce(iand:iand_acc) &
			  reduce(ieor:ieor_acc)
     iacc = ior (iacc, i)
     iand_acc = iand (iand_acc, i)
     ieor_acc = ieor (ieor_acc, i)
  end do
  do concurrent (i = 1:n) reduce(.and.:lall) reduce(.or.:lany) &
			  reduce(.eqv.:leqv) reduce(.neqv.:lneqv)
     lall = lall .and. (a(i) > 0.0)
     lany = lany .or. (a(i) > 0.0)
     leqv = leqv .eqv. (a(i) > 0.0)
     lneqv = lneqv .neqv. (a(i) > 0.0)
  end do
end subroutine reductions

subroutine locals (a, b, n)
  integer :: n, i, scratch, seed
  real :: a(n), b(n)
  seed = 7
  do concurrent (i = 1:n) local(scratch) local_init(seed) shared(a, b)
     scratch = i + seed
     seed = seed + 1
     b(i) = a(scratch - seed + 1)
  end do
end subroutine locals

! { dg-final { scan-tree-dump "reduction\\(\\+:s\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(\\*:p\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(max:rmax\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(min:rmin\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(\\|:iacc\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(&:iand_acc\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(\\^:ieor_acc\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(&&:lall\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(\\|\\|:lany\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(==:leqv\\)" "original" } }
! { dg-final { scan-tree-dump "reduction\\(!=:lneqv\\)" "original" } }
! { dg-final { scan-tree-dump "shared\\(a\\) shared\\(b\\)" "original" } }
! { dg-final { scan-tree-dump-times "#pragma omp parallel" 5 "original" } }
! { dg-final { scan-tree-dump-not "private\\((scratch|seed)\\)" "original" } }
