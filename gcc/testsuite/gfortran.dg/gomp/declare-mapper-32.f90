! { dg-do compile }
! { dg-additional-options "-fcheck=bounds -fdump-tree-original" }

! Verify that gfc_trans_omp_clauses() flushes se.pre and se.post into
! iter_block after walking n->expr->ref (before consuming 'inner'), so that
! subscript temporaries and -fcheck=bounds checks from intermediate AR_ELEMENT
! references are not dropped across:
!   1. Mapper ref_ptr REF_COMPONENT paths (scalar pointer and array pointer
!      descriptor reached through q_alloc%outer(idx(k + 1)))
!   2. Normal derived-type pointer component mapping
!   3. Pointer component with subcomponent mapped elsewhere (GOMP_MAP_ALLOC)
!   4. Non-pointer derived-type component mapping
!   5. AR_FULL descriptor array component (gfc_map_array_descriptor)
!   6. AR_FULL explicit-shape array component
!   7. AR_ELEMENT array component (gfc_trans_omp_array_section)

module m_se_flush
  implicit none

  type inner_t
    integer :: x
  end type inner_t

  type plain_t
    integer :: x
  end type plain_t

  type outer_t
    type(inner_t), pointer :: ptr => null()
    type(inner_t), pointer :: arr(:) => null()
    type(plain_t), pointer :: ptr_plain => null()
    type(plain_t), pointer :: arr_plain(:) => null()
    type(plain_t) :: sub_plain
    integer :: fixed_arr(4)
  end type outer_t

  type top_alloc_t
    type(outer_t), allocatable :: outer(:)
  end type top_alloc_t

  type top_t
    type(outer_t) :: outer(4)
  end type top_t

  !$omp declare mapper(inner_t :: v) map(tofrom: v%x)

contains

  integer function idx (n)
    integer, intent(in) :: n
    idx = n
  end function idx

  subroutine test_se_flush (q, k, i)
    type(top_t), intent(inout) :: q
    integer, intent(in) :: k, i
    type(top_alloc_t) :: q_alloc

    ! 1a. Mapper ref_ptr (REF_COMPONENT scalar pointer) + v%x:
    !     2x (*k + 1) and 2x lower/upper bounds checks on q_alloc%outer.
    !$omp target map(q_alloc%outer(idx(k + 1))%ptr)
    !$omp end target

    ! 1b. Mapper ref_ptr (REF_COMPONENT array pointer descriptor) + v%x:
    !     2x (*k + 1) and 2x lower/upper bounds checks on q_alloc%outer.
    !$omp target map(q_alloc%outer(idx(k + 1))%arr(1))
    !$omp end target

    ! 2. Non-mapper REF_COMPONENT pointer:
    !    1x (*k + 1) and 1x lower/upper bounds check on q%outer.
    !$omp target map(q%outer(idx(k + 1))%ptr_plain)
    !$omp end target

    ! 3. Non-mapper REF_COMPONENT pointer with subcomponent mapped elsewhere
    !    (if (ref2->next) -> GOMP_MAP_ALLOC -> goto finalize_map_clause):
    !    2x lower/upper bounds checks on q%outer (1 from ptr_plain, 1 from %x).
    !$omp target map(q%outer(i)%ptr_plain, q%outer(i)%ptr_plain%x)
    !$omp end target

    ! 4. Non-mapper REF_COMPONENT non-pointer derived type:
    !    1x (*k + 1) and 1x lower/upper bounds check on q%outer.
    !$omp target map(q%outer(idx(k + 1))%sub_plain)
    !$omp end target

    ! 5. Non-mapper AR_FULL descriptor array (gfc_map_array_descriptor):
    !    1x (*k + 1) and 1x lower/upper bounds check on q%outer.
    !$omp target map(q%outer(idx(k + 1))%arr_plain)
    !$omp end target

    ! 6. Non-mapper AR_FULL explicit-shape array:
    !    1x (*k + 1) and 1x lower/upper bounds check on q%outer.
    !$omp target map(q%outer(idx(k + 1))%fixed_arr)
    !$omp end target

    ! 7. Non-mapper AR_ELEMENT array component (gfc_trans_omp_array_section):
    !    2x (*k + 1) and 2x lower/upper bounds checks on q%outer
    !    (1 from inner used by PSET/ATTACH_DETACH, 1 from array_section's se).
    !$omp target map(q%outer(idx(k + 1))%arr_plain(1))
    !$omp end target
  end subroutine test_se_flush

end module m_se_flush

! Every idx(k + 1) subscript temporary must be initialized before use:
!   1a (2) + 1b (2) + 2 (1) + 4 (1) + 5 (1) + 6 (1) + 7 (2) = 10.
! { dg-final { scan-tree-dump-times "= \\*k \\+ 1;" 10 "original" } }

! Runtime bounds checks for q_alloc%outer: 1a (2) + 1b (2) = 4 lower, 4 upper.
! { dg-final { scan-tree-dump-times "of array .'q_alloc%%outer.' below lower bound of" 4 "original" } }
! { dg-final { scan-tree-dump-times "of array .'q_alloc%%outer.' above upper bound of" 4 "original" } }

! Runtime bounds checks for q%outer: 2 (1) + 3 (2) + 4 (1) + 5 (1) + 6 (1) + 7 (2) = 8 lower, 8 upper.
! { dg-final { scan-tree-dump-times "of array .'q%%outer.' below lower bound of" 8 "original" } }
! { dg-final { scan-tree-dump-times "of array .'q%%outer.' above upper bound of" 8 "original" } }
