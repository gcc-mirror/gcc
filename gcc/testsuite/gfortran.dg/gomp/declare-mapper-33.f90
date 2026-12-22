! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }
!
! Verify that recursive mapper instantiation on a non-pointer subcomponent
! reached through an outer pointer component does not re-scan the inherited
! ref prefix and emit a duplicate ref_ptr clause stamped with the inner
! clause's modifiers (present, always, delete), while still emitting ref_ptr
! for newly introduced nested pointer components and non-placeholder variables.

module m_nested_ref_ptr
  implicit none

  type :: leaf_t
    integer :: z
  end type leaf_t

  type :: inner_t
    integer :: x
    type(leaf_t) :: leaf
  end type inner_t

  type :: mid_t
    type(inner_t) :: sub
    type(inner_t), pointer :: iptr => null ()
  end type mid_t

  type :: outer_t
    type(mid_t), pointer :: arr(:) => null ()
    type(mid_t), pointer :: ptr => null ()
  end type outer_t

  type :: ghold_t
    type(inner_t), pointer :: garr(:) => null ()
  end type ghold_t

  type(ghold_t) :: g_hold

  !$omp declare mapper(leaf_t :: w) map(tofrom: w%z)
  !$omp declare mapper(inner_t :: w) map(tofrom: w%x)
  !$omp declare mapper(m_inner_leaf : inner_t :: w) map(present, tofrom: w%leaf)

  !$omp declare mapper(m_mid_pres : mid_t :: v) map(present, tofrom: v%sub)
  !$omp declare mapper(m_mid_always : mid_t :: v) map(always, tofrom: v%sub)
  !$omp declare mapper(m_mid_del : mid_t :: v) map(delete: v%sub)
  !$omp declare mapper(m_mid_3lvl : mid_t :: v) map(mapper(m_inner_leaf), tofrom: v%sub)
  !$omp declare mapper(m_mid_iptr : mid_t :: v) map(always, tofrom: v%iptr)
  !$omp declare mapper(m_mid_modvar : mid_t :: v) map(tofrom: v%sub, g_hold%garr(1))

contains

  ! Case 1: Leaked 'present' on standalone target / target data / target enter data.
  subroutine test_present_no_leak (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(mapper(m_mid_pres), tofrom: p%arr(1))
      p%arr(1)%sub%x = 1
    !$omp end target

    !$omp target data map(mapper(m_mid_pres), tofrom: p%ptr)
      !$omp target map(present, tofrom: p%ptr%sub%x)
        p%ptr%sub%x = 2
      !$omp end target
    !$omp end target data

    !$omp target enter data map(mapper(m_mid_pres), to: p%arr(1))
    !$omp target enter data map(mapper(m_mid_pres), to: p%ptr)
  end subroutine test_present_no_leak

  ! Case 2: Leaked 'always' on p%arr / p%ptr.
  subroutine test_always_no_leak (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(mapper(m_mid_always), tofrom: p%arr(1))
      p%arr(1)%sub%x = 3
    !$omp end target

    !$omp target map(mapper(m_mid_always), tofrom: p%ptr)
      p%ptr%sub%x = 4
    !$omp end target
  end subroutine test_always_no_leak

  ! Case 3: Containing struct p mapped on the same construct
  ! (previously rejected by omp_check_mapping_compatibility()).
  subroutine test_whole_struct_compat (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(tofrom: p) map(mapper(m_mid_pres), tofrom: p%arr(1))
      p%arr(1)%sub%x = 5
    !$omp end target

    !$omp target map(tofrom: p) map(mapper(m_mid_always), tofrom: p%arr(1))
      p%arr(1)%sub%x = 6
    !$omp end target

    !$omp target map(tofrom: p) map(mapper(m_mid_pres), tofrom: p%ptr)
      p%ptr%sub%x = 7
    !$omp end target

    !$omp target exit data map(from: p) map(mapper(m_mid_del), from: p%arr(1))
    !$omp target exit data map(release: p) map(mapper(m_mid_del), release: p%ptr)
  end subroutine test_whole_struct_compat

  ! Case 4: 3-level nested mappers (p%ptr -> v%sub -> w%leaf with present).
  subroutine test_three_level (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(mapper(m_mid_3lvl), tofrom: p%ptr)
      p%ptr%sub%leaf%z = 8
    !$omp end target
  end subroutine test_three_level

  ! Case 5: Nested pointer component (v%iptr) MUST still get its own ref_ptr,
  ! without leaking 'always' onto p%ptr.
  subroutine test_nested_ptr_kept (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(mapper(m_mid_iptr), tofrom: p%ptr)
      p%ptr%iptr%x = 9
    !$omp end target
  end subroutine test_nested_ptr_kept

  ! Case 6: Non-placeholder module variable with a pointer component inside a
  ! mapper MUST still get its own ref_ptr, without duplicating p%arr.
  subroutine test_non_placeholder_kept (p)
    type(outer_t), intent(inout) :: p

    !$omp target map(mapper(m_mid_modvar), tofrom: p%arr(1))
      p%arr(1)%sub%x = 10
      g_hold%garr(1)%x = 11
    !$omp end target
  end subroutine test_non_placeholder_kept

end module m_nested_ref_ptr

! Outer p->arr and p->ptr must never receive leaked present/always/delete modifiers:
! { dg-final { scan-tree-dump-not "map\\(present,to:p->arr" "original" } }
! { dg-final { scan-tree-dump-not "map\\(present,alloc:p->ptr " "original" } }
! { dg-final { scan-tree-dump-not "map\\(always,to:p->arr" "original" } }
! { dg-final { scan-tree-dump-not "map\\(always,alloc:p->ptr " "original" } }
! { dg-final { scan-tree-dump-not "map\\(delete:p->arr" "original" } }
! { dg-final { scan-tree-dump-not "map\\(delete:p->ptr " "original" } }
!
! Exactly one ref_ptr for p->arr per invoking construct (6 total:
! 2 in test_present_no_leak, 1 in test_always_no_leak, 2 in test_whole_struct_compat,
! 1 in test_non_placeholder_kept; plus 1 release in test_whole_struct_compat):
! { dg-final { scan-tree-dump-times "map\\(to:p->arr \\\[len: \[0-9\]+\\\]\\)" 6 "original" } }
! { dg-final { scan-tree-dump-times "map\\(release:p->arr \\\[len: \[0-9\]+\\\]\\)" 1 "original" } }
!
! Exactly one ref_ptr for p->ptr per invoking construct (6 alloc total:
! 2 in test_present_no_leak, 1 in test_always_no_leak, 1 in test_whole_struct_compat,
! 1 in test_three_level, 1 in test_nested_ptr_kept; plus 1 release in test_whole_struct_compat):
! { dg-final { scan-tree-dump-times "map\\(alloc:p->ptr \\\[len: \[0-9\]+\\\]\\)" 6 "original" } }
! { dg-final { scan-tree-dump-times "map\\(release:p->ptr \\\[len: \[0-9\]+\\\]\\)" 1 "original" } }
!
! Newly introduced nested pointer component p->ptr->iptr MUST get its own ref_ptr:
! { dg-final { scan-tree-dump-times "map\\(alloc:p->ptr->iptr \\\[len: \[0-9\]+\\\]\\)" 1 "original" } }
!
! Non-placeholder module variable g_hold.garr MUST still get its own ref_ptr:
! { dg-final { scan-tree-dump-times "map\\(to:g_hold\\.garr \\\[len: \[0-9\]+\\\]\\)" 1 "original" } }
