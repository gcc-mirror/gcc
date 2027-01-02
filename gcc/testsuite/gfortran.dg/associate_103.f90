! { dg-do run }
!
! PR 125012
!
module m
  implicit none
  abstract interface
    function init_i (x) result (y)
      real, intent(in) :: x(:)
      real, allocatable :: y(:)
    end function
  end interface
  type field
    private
    real, allocatable :: v(:)
  contains
    procedure :: double
    generic :: operator(.dbl.) => double
  end type
  interface field
    procedure make
  end interface
  type s
    integer :: n = 3
    procedure(scale_i), pointer, nopass :: pp => null ()
    procedure(self_i), pointer :: ps => null ()
  end type
  abstract interface
    function scale_i (x) result (y)
      import s
      integer, intent(in) :: x
      type(s) :: y
    end function
    function self_i (this, k) result (y)
      import s
      class(s), intent(in) :: this
      integer, intent(in) :: k
      type(s) :: y
    end function
  end interface
contains
  function make (f, n) result (r)
    procedure(init_i), pointer, intent(in) :: f
    integer, intent(in) :: n
    type(field) :: r
    integer :: i
    r%v = f ([(real (i), i=1, n)])
  end function
  function double (f) result (r)
    class(field), intent(in) :: f
    type(field) :: r
    r%v = 2 * f%v
  end function
  real function total (f)
    type(field), intent(in) :: f
    total = sum (f%v)
  end function
end module

module n
  use m
  implicit none
  procedure(init_i), pointer :: p => twice
contains
  subroutine go (dum)
    procedure(init_i) :: dum
    type(s) :: x
    procedure(init_i), pointer :: q
    procedure(scale_i), pointer :: r
    q => twice
    r => sc
    x%pp => sc
    x%ps => se
    associate (args => conf ())
      associate (f => field (p, args%n), g => field (q, args%n + 1))
        if (total (f) /= 12 .or. total (g) /= 20) stop 1
      end associate
    end associate
    associate (d => .dbl. field (p, 3))
      associate (args => conf (), e => half (d))
        if (total (d) /= 24 .or. e /= 12 .or. args%n /= 3) stop 4
      end associate
    end associate
    associate (a => x%pp (4), b => x%ps (5), c => r (6))
      if (a%n /= 4 .or. b%n /= 8 .or. c%n /= 6) stop 2
    end associate
    associate (d => dum ([1.0, 2.0]))
      if (size (d) /= 2 .or. d(2) /= 4) stop 3
    end associate
  end subroutine
  function half (f) result (r)
    type(field), intent(in) :: f
    real :: r
    r = total (f) / 2
  end function
  function conf () result (r)
    type(s) :: r
  end function
  function twice (x) result (y)
    real, intent(in) :: x(:)
    real, allocatable :: y(:)
    y = 2 * x
  end function
  function sc (x) result (y)
    integer, intent(in) :: x
    type(s) :: y
    y%n = x
  end function
  function se (this, k) result (y)
    class(s), intent(in) :: this
    integer, intent(in) :: k
    type(s) :: y
    y%n = this%n + k
  end function
end module
  use n
  call go (twice)
end
