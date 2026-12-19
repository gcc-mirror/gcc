! { dg-do compile }
! { dg-options "-fcoarray=single" }
! Expected to be REJECTED.
! F2023 C825: an entity whose type has a coarray potential subobject component shall not be a function result.
module m_pdt_coarray_c829_2
  type :: t(k)
    integer, kind :: k = 4
    real(k), allocatable :: c(:)[:]
  end type
contains
  function f () result (r)   ! { dg-error "Function result" }
    type(t(4)) :: r
  end function
end module
program p
end program
