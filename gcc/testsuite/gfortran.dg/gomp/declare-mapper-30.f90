! { dg-do compile }
! { dg-additional-options "-fdump-tree-original" }

! Test that resolving expanded !$omp declare mapper clauses does not
! spuriously reject valid code via check_host_association() or
! check_import_status() / check_sym_import_status() (F2018 C8102):
!   1a. Module mapper mapping module array g(1:5) invoked from a contained
!       subroutine with 'use m, only: t' whose host has a sibling contained
!       procedure named 'g'.
!   1b. Module-level mapper mapping module array h(1:5) invoked from a module
!       subroutine that has a contained procedure named 'h'.
!   2a. Module mapper mapping non-imported module array g(1:5) and scalar gs
!       invoked from a contained subroutine with 'import, none'.
!   2b. Module mapper invoked inside a BLOCK construct with 'import, none'.
!   2c. Host-scoped mapper mapping non-imported host array h(1:5) and scalar hs
!       invoked from a contained subroutine with 'import, only: t'.
!   2d. Host-scoped mapper invoked inside a BLOCK construct with 'import, only'.
!   3a. Hybrid expression: module mapper mapping v%arr(1:k) (placeholder base
!       + module subscript variable) under 'import, none' and sibling proc 'k'.
!   3b. Hybrid expression: module mapper mapping g_hyb(1:v%idx) (module array
!       base + substituted placeholder subscript) under 'import, none' and
!       sibling proc 'g_hyb'.
!   3c. Hybrid expression: host-scoped mapper mapping v%arr(1:hk) under
!       'import, only: t_loc'.
!   3d. Nested mapper on non-placeholder module variable g_obj under
!       'import, none' and sibling proc 'g_obj'.

module m_mapper_scope
  implicit none

  type t
    integer :: x
  end type t

  integer :: g(10)
  integer :: gs

  !$omp declare mapper(t :: v) map(tofrom: v%x, g(1:5), gs)
end module m_mapper_scope

module m_same_mod_shadow
  implicit none

  type t_sm
    integer :: x
  end type t_sm

  integer :: h(10)

  !$omp declare mapper(t_sm :: v) map(tofrom: v%x, h(1:5))

contains

  ! 1b. Module subroutine with contained procedure 'h' shadowing module array 'h'.
  subroutine test_same_mod_shadow ()
    type(t_sm) :: a
    integer :: r

    r = h (1) ! internal function
    !$omp target map(tofrom: a)
      a%x = r
    !$omp end target
  contains
    integer function h (i)
      integer, intent(in) :: i
      h = i + 1
    end function h
  end subroutine test_same_mod_shadow

end module m_same_mod_shadow

module m_mapper_hybrid
  implicit none

  type t_inner
    integer :: y
  end type t_inner

  !$omp declare mapper(t_inner :: w) map(tofrom: w%y)

  type t_hyb
    integer :: idx
    integer :: arr(10)
  end type t_hyb

  integer :: k
  integer :: g_hyb(10)
  type(t_inner) :: g_obj(4)

  !$omp declare mapper(m_sub : t_hyb :: v) map(tofrom: v%arr(1:k))
  !$omp declare mapper(m_base : t_hyb :: v) map(tofrom: v%idx, g_hyb(1:v%idx))
  !$omp declare mapper(m_nest : t_hyb :: v) map(tofrom: v%idx, g_obj(1))
end module m_mapper_hybrid

! 1a & 2a & 2b: Module mapper with sibling contained function 'g' and IMPORT, NONE.
subroutine test_mod_mapper_host_and_import ()
  implicit none

  call inner_sibling_g ()
  call inner_import_none ()

  ! 2b. BLOCK construct with IMPORT, NONE and USE of module mapper.
  block
    use m_mapper_scope, only: t
    import, none
    type(t) :: b
    !$omp target map(tofrom: b)
      b%x = 3
    !$omp end target
  end block

contains

  ! 1a. Sibling contained procedure 'g' must not hijack module array g(1:5).
  subroutine inner_sibling_g ()
    use m_mapper_scope, only: t
    implicit none
    type(t) :: a
    integer :: r

    r = g (1)
    !$omp target map(tofrom: a)
      a%x = r
    !$omp end target
  end subroutine inner_sibling_g

  ! 2a. Contained subroutine with IMPORT, NONE and USE of module mapper.
  subroutine inner_import_none ()
    use m_mapper_scope, only: t
    import, none
    implicit none
    type(t) :: a

    !$omp target map(tofrom: a)
      a%x = 2
    !$omp end target
  end subroutine inner_import_none

  integer function g (i)
    integer, intent(in) :: i
    g = i * 2
  end function g

end subroutine test_mod_mapper_host_and_import

! 2c & 2d: Host-scoped mapper with IMPORT, ONLY in contained sub and BLOCK.
subroutine test_host_mapper_import_only ()
  implicit none

  type t_host
    integer :: x
  end type t_host

  integer :: h(10)
  integer :: hs
  type(t_host) :: ah

  !$omp declare mapper(t_host :: v) map(tofrom: v%x, h(1:5), hs)

  h = 0
  hs = 0
  ah%x = 0

  call inner_import_only ()

  ! 2d. BLOCK construct with IMPORT, ONLY (h and hs not imported).
  block
    import, only: t_host, ah
    !$omp target map(tofrom: ah)
      ah%x = 5
    !$omp end target
  end block

contains

  ! 2c. Contained subroutine with IMPORT, ONLY: t_host (h and hs not imported).
  subroutine inner_import_only ()
    import, only: t_host
    implicit none
    type(t_host) :: a

    !$omp target map(tofrom: a)
      a%x = 4
    !$omp end target
  end subroutine inner_import_only

end subroutine test_host_mapper_import_only

! 3a & 3b & 3d: Hybrid expressions and nested non-placeholder module mapper
! under sibling contained procedures and IMPORT, NONE.
subroutine test_hybrid_and_nested ()
  implicit none

  call inner_hybrid_sibling ()
  call inner_hybrid_import_none ()

contains

  subroutine inner_hybrid_sibling ()
    use m_mapper_hybrid, only: t_hyb
    implicit none
    type(t_hyb) :: a
    integer :: r

    r = k (1) + g_hyb (1) + g_obj (1)
    a%idx = 3
    !$omp target map(mapper(m_sub), tofrom: a)
      a%arr(1) = r
    !$omp end target

    !$omp target map(mapper(m_base), tofrom: a)
      a%idx = 4
    !$omp end target

    !$omp target map(mapper(m_nest), tofrom: a)
      a%idx = 5
    !$omp end target
  end subroutine inner_hybrid_sibling

  subroutine inner_hybrid_import_none ()
    use m_mapper_hybrid, only: t_hyb
    import, none
    implicit none
    type(t_hyb) :: a

    a%idx = 3
    !$omp target map(mapper(m_sub), tofrom: a)
      a%arr(1) = 1
    !$omp end target

    !$omp target map(mapper(m_base), tofrom: a)
      a%idx = 4
    !$omp end target

    !$omp target map(mapper(m_nest), tofrom: a)
      a%idx = 5
    !$omp end target
  end subroutine inner_hybrid_import_none

  integer function k (i)
    integer, intent(in) :: i
    k = i
  end function k

  integer function g_hyb (i)
    integer, intent(in) :: i
    g_hyb = i
  end function g_hyb

  integer function g_obj (i)
    integer, intent(in) :: i
    g_obj = i
  end function g_obj

end subroutine test_hybrid_and_nested

! 3c: Host-scoped hybrid mapper v%arr(1:hk) under IMPORT, ONLY.
subroutine test_host_hybrid_import_only ()
  implicit none

  type t_loc
    integer :: arr(10)
  end type t_loc

  integer :: hk

  !$omp declare mapper(t_loc :: v) map(tofrom: v%arr(1:hk))

  hk = 5
  call inner_loc ()

contains

  subroutine inner_loc ()
    import, only: t_loc
    implicit none
    type(t_loc) :: a

    !$omp target map(tofrom: a)
      a%arr(1) = 7
    !$omp end target
  end subroutine inner_loc

end subroutine test_host_hybrid_import_only

! Verify module array g(1:5) and scalar gs were mapped in 1a, 2a, 2b (3 times).
! { dg-final { scan-tree-dump-times "map\\(tofrom:g\\\[\[^\n\r\]*\\\] \\\[len:" 3 "original" } }
! { dg-final { scan-tree-dump-times "map\\(tofrom:gs\\)" 3 "original" } }

! Verify module/host array h(1:5) was mapped in 1b, 2c, 2d (3 times).
! { dg-final { scan-tree-dump-times "map\\(tofrom:h\\\[\[^\n\r\]*\\\] \\\[len:" 3 "original" } }

! Verify hybrid g_hyb(1:a%idx) and nested g_obj(1)%y were mapped (2 times each).
! { dg-final { scan-tree-dump-times "map\\(tofrom:g_hyb\\\[\[^\n\r\]*\\\] \\\[len:" 2 "original" } }
! { dg-final { scan-tree-dump-times "map\\(tofrom:g_obj\\\[0\\\]\\.y\\)" 2 "original" } }
