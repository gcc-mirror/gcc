! { dg-do run }
!
! Check that module-serialized specification expressions referencing
! allocatable scalar coarray components of derived types (intrinsic,
! derived-type, and polymorphic) are resolved properly by find_array_spec.

module m_scalar_coarray_comp
  implicit none

  type t2
    integer :: n
  end type t2

  type t_co
    integer, allocatable :: c[:]
    type(t2), allocatable :: tc[:]
  end type t_co

  type t_class_co
    class(t2), allocatable :: cc[:]
  end type t_class_co

contains
  function f1 (x) result (res)
    type(t_co), intent(in) :: x
    integer :: res(x%c)
    res = x%c
  end function f1

  function f2 (x) result (res)
    type(t_co), intent(in) :: x
    integer :: res(x%tc%n)
    res = x%tc%n
  end function f2

  function f3 (x) result (res)
    type(t_class_co), intent(in) :: x
    integer :: res(x%cc%n)
    res = x%cc%n
  end function f3

  function f4 (x) result (res)
    type(t_co), intent(in) :: x
    integer :: res(lcobound (x%c, 1))
    res = lcobound (x%c, 1) 
  end function f4
end module m_scalar_coarray_comp 

program p
  use m_scalar_coarray_comp 
  implicit none

  type(t_co) :: a
  type(t_class_co) :: b
  integer, allocatable :: r(:)

  allocate (a%c[2:*])
  allocate (a%tc[*])
  allocate (b%cc[*], source = t2 (5)) 
  a%c = 3
  a%tc%n = 4

  r = f1 (a)
  if (size (r) /= 3 .or. any (r /= 3)) stop 1
  r = f2 (a)
  if (size (r) /= 4 .or. any (r /= 4)) stop 2
  r = f3 (b) 
  if (size (r) /= 5 .or. any (r /= 5)) stop 3
  r = f4 (a)
  if (size (r) /= 2 .or. any (r /= 2)) stop 4

  deallocate (a%c, a%tc, b%cc)
end program p

