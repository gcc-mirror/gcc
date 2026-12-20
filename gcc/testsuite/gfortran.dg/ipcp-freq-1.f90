! PR ipa/127171
! { dg-do compile }
! { dg-options "-O3 -fno-inline -fchecking=1 -fdump-ipa-cp-details" }

! Verify that when a scalar parameter lattice overflows
! param_ipa_cp_value_list_size (default 8) with distinct constant-pool
! objects (CONST_DECL / DECL_IN_CONSTANT_POOL), hash_ipcp_value and
! values_equal_for_ipcp_p stay consistent and IPA-CP recovers the frequent
! value cleanly.

module m
  implicit none
  private :: callee
  interface
    subroutine sink (x)
      integer, intent(in) :: x
    end subroutine
  end interface
contains
  subroutine callee (x, n)
    integer, intent(in) :: x, n
    integer :: i
    do i = 1, n
      if (x == 42) then
        call sink (i + 1)
      else
        call sink (x + i)
        call sink (x * 2 + i)
        call sink (x * 3 + i)
      end if
    end do
  end subroutine

  subroutine c1 (n); integer, intent(in) :: n; call callee (1, n); end subroutine
  subroutine c2 (n); integer, intent(in) :: n; call callee (2, n); end subroutine
  subroutine c3 (n); integer, intent(in) :: n; call callee (3, n); end subroutine
  subroutine c4 (n); integer, intent(in) :: n; call callee (4, n); end subroutine
  subroutine c5 (n); integer, intent(in) :: n; call callee (5, n); end subroutine
  subroutine c6 (n); integer, intent(in) :: n; call callee (6, n); end subroutine
  subroutine c7 (n); integer, intent(in) :: n; call callee (7, n); end subroutine
  subroutine c8 (n); integer, intent(in) :: n; call callee (8, n); end subroutine
  subroutine c9 (n); integer, intent(in) :: n; call callee (9, n); end subroutine

  subroutine h1 (n); integer, intent(in) :: n; call callee (42, n); call sink (1); end subroutine
  subroutine h2 (n); integer, intent(in) :: n; call callee (42, n); call sink (2); end subroutine
  subroutine h3 (n); integer, intent(in) :: n; call callee (42, n); call sink (3); end subroutine
  subroutine h4 (n); integer, intent(in) :: n; call callee (42, n); call sink (4); end subroutine
  subroutine h5 (n); integer, intent(in) :: n; call callee (42, n); call sink (5); end subroutine
end module

! { dg-final { scan-ipa-dump "Recovered 1 frequent values for overflowed param 0 of callee" "cp" } }
! { dg-final { scan-ipa-dump "Creating a specialized node of callee" "cp" } }
