! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! { dg-ice ""  }  ! ICE - because:

! The problem is that desc.span is used for pointer arrays (and also for polymorphism)
! but the gimplify.cc does not handle POINTER_PLUS_EXPR (desc.data, ...) bases.



! Verify that ref_ptr mapping for a nested pointer component still maps
! intermediate array descriptors (mid_descr) instead of skipping past them.

subroutine test_mid_descr_ref_ptr ()
  implicit none

  type inner_t
    integer :: x
  end type inner_t

  type outer_t
    type(inner_t), pointer :: arr(:)
    type(inner_t), pointer :: ptr
  end type outer_t

  type top_t
    type(outer_t), pointer :: outer(:)
  end type top_t

  !$omp declare mapper(inner_t :: v) map(v%x)

  type(top_t) :: q

  !$omp target map(q%outer(1)%arr(1))
    q%outer(1)%arr(1)%x = 1
  !$omp end target

  !$omp target map(q%outer(1)%ptr)
    q%outer(1)%ptr%x = 2
  !$omp end target
end subroutine test_mid_descr_ref_ptr

! { dg-final { scan-tree-dump-times "map\\(to:q\\.outer \\\[pointer set, len: \[0-9\]+\\\]\\)" 2 "original" } }
