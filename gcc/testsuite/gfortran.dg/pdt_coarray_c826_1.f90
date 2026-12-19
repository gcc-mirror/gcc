! { dg-do compile }
! { dg-options "-fcoarray=single" }
! Expected to be REJECTED.
! F2023 C826: an object with a coarray potential subobject component shall be an associate name or a dummy argument, or have the ALLOCATABLE or SAVE attribute.
module m_pdt_coarray_c830_1
  type :: t(k)
    integer, kind :: k = 4
    real(k), allocatable :: c(:)[:]
  end type
end module
program p
  use m_pdt_coarray_c830_1
  call s
contains
  subroutine s
    use m_pdt_coarray_c830_1
    type(t(4)) :: x             ! { dg-error "coarray" }
  end subroutine
end program
