! { dg-do compile }
! { dg-options "-fcoarray=single" }
! Expected to be REJECTED.
! F2023 C825: an entity whose type has a coarray potential subobject component shall not be a pointer.
module m_pdt_coarray_c829_1
  type :: t(k)
    integer, kind :: k = 4
    real(k), allocatable :: c(:)[:]
  end type
end module
program p
  use m_pdt_coarray_c829_1
  type(t(4)), pointer :: ptr     ! { dg-error "pointer" }
end program
