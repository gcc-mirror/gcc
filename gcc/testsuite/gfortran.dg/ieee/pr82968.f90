! { dg-do run }
! PR fortran/82968
! Misaligned IEEE_STATUS_TYPE components must not fault.

  use :: ieee_arithmetic
  implicit none

  type :: holder
    character(len=1) :: pad1
    type(ieee_status_type) :: s1
    character(len=1) :: pad2
    type(ieee_status_type) :: s2
  end type

  type(holder) :: h
  type(ieee_round_type) :: mode
  real :: x

  if (.not. (ieee_support_rounding (ieee_down, x) &
             .and. ieee_support_rounding (ieee_up, x))) stop

  call ieee_set_rounding_mode (ieee_down)
  call ieee_get_status (h%s1)
  call ieee_set_rounding_mode (ieee_up)
  call ieee_get_status (h%s2)
  call ieee_set_rounding_mode (ieee_nearest)

  call ieee_set_status (h%s1)
  call ieee_get_rounding_mode (mode)
  if (mode /= ieee_down) stop 1

  call ieee_set_status (h%s2)
  call ieee_get_rounding_mode (mode)
  if (mode /= ieee_up) stop 2
end
