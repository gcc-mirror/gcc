! { dg-do run }
!
! PR 125012
!
module m
  implicit none
  type t
    integer :: n = 2
  contains
    procedure :: mat
    procedure :: cls
    procedure :: vals
  end type
  type h
    integer :: k(2)
  end type
contains
  subroutine s
    type(t) :: x
    associate (d => x%mat ())
      associate (e => mul ([1, 2], d))
        if (any (shape (e%k) /= [2]) .or. e%k(1) /= 4) stop 1
      end associate
      associate (d2 => d)
        associate (e => mul ([1, 2], d2), g => d2)
          if (e%k(2) /= 12 .or. g(2,2) /= 4 .or. size (g) /= 4) stop 2
        end associate
      end associate
    end associate
    associate (q => vec (2), d => x%mat (), c => x%cls ())
      associate (e => mul (q, d), f => mul (c%n * [1, 1], d))
        if (any (e%k /= [4, 12]) .or. any (f%k /= [8, 12])) stop 3
      end associate
      associate (e => c%mat (), f => mul (c%vals (), d))
        if (e(2,2) /= 4 .or. any (f%k /= [8, 12])) stop 5
      end associate
      if (size (d, 1) /= 2 .or. d(2,1) /= 2) stop 4
    end associate
  end subroutine
  function mul (v, d) result (r)
    integer, intent(in) :: v(:), d(:,:)
    type(h) :: r
    r%k = v * [sum (d(1,:)), sum (d(2,:))]
  end function
  function vec (n) result (r)
    integer, intent(in) :: n
    integer :: r(n), i
    r = [(i, i=1, n)]
  end function
  function mat (x) result (r)
    class(t), intent(in) :: x
    integer :: r(x%n, x%n)
    r = reshape ([1, 2, 3, 4], [2, 2])
  end function
  function vals (x) result (r)
    class(t), intent(in) :: x
    integer :: r(2)
    r = x%n
  end function
  function cls (x) result (r)
    class(t), intent(in) :: x
    class(t), allocatable :: r
    allocate (r, source=x)
  end function
end module
  use m
  call s
end
