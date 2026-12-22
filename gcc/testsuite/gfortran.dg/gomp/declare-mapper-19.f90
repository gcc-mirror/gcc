! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test that USE-renamed module variables mapped via a user-defined mapper
! resolve the correct symtree, both standalone, when shadowed by a local
! variable with the original name, and inside a BLOCK construct.

module m_renamed
  implicit none
  type t
    integer :: x
  end type t
  !$omp declare mapper(t :: v) map(tofrom: v%x)
  type(t) :: orig_var
end module m_renamed

subroutine test_renamed_only ()
  use m_renamed, only: t, local_var => orig_var
  implicit none

  !$omp target map(tofrom: local_var)
    local_var%x = 1
  !$omp end target
end subroutine test_renamed_only

subroutine test_renamed_with_shadow ()
  use m_renamed, only: t, local_var => orig_var
  implicit none
  integer :: orig_var

  orig_var = 0
  !$omp target map(tofrom: local_var)
    local_var%x = 2
  !$omp end target
end subroutine test_renamed_with_shadow

subroutine test_renamed_in_block ()
  implicit none
  block
    use m_renamed, only: t, blk_var => orig_var
    !$omp target map(tofrom: blk_var)
      blk_var%x = 3
    !$omp end target
  end block
end subroutine test_renamed_in_block

! { dg-final { scan-tree-dump-times "#pragma omp target map\\(tofrom:orig_var\\.x\\)" 3 "original" } }
