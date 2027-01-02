! { dg-do run }
!
! PR 125012
!
module m
  implicit none
  type t
    integer :: i = 0
  contains
    procedure, private :: add, addi, neg, g1, g2
    generic :: operator(+) => add, addi
    generic :: operator(.neg.) => neg
    generic :: get => g1, g2
  end type
  type, extends(t) :: u
  end type
  type :: w
    type(u) :: c(2)
  end type
  interface operator(*)
    procedure mul
  end interface
contains
  subroutine operators
    class(t), allocatable :: a
    type(u) :: b
    type(w) :: x
    allocate (a, source=t(1))
    b%i = 2
    x%c(1)%i = 5
    x%c(2)%i = 6
    associate (c => a + b, d => .neg. (b + 3), e => (a + b) + 4, &
               f => .neg. a%get (7))
      if (c%i /= 3 .or. d%i /= -5 .or. e%i /= 7 .or. f%i /= -8) stop 1
    end associate
    associate (c => b%get (2.0), d => x%c(2)%get (1), &
               e => a%get (1) + b%get (2))
      if (c%i /= 4 .or. d%i /= 7 .or. e%i /= 6) stop 2
    end associate
    associate (c => a * b, d => (a * b) + 1)
      if (c%i /= 2 .or. d%i /= 3) stop 3
    end associate
  end subroutine
  subroutine nesting (n)
    integer, intent(out) :: n
    integer :: j
    n = 0
    lp: do j = 1, 4
      outer: associate (x => local (j)); associate (y => local (x%k + 1))
          if (x%k == 2) cycle lp
          if (y%k == 4) goto 10
          associate (associate => 1, s => "end associate ! '")
            n = n + associate * y%k + len (s)
          end associate
10        continue
        END ASSOCIATE ; if (x%k == 4) exit outer
        n = n + 100 ! don't stop here: end associate
      end associate &
        outer
      n = n + 1000
    end do lp
  end subroutine
  function local (i) result (r)
    integer, intent(in) :: i
    type hidden
      integer :: k
    end type
    type(hidden) :: r
    r%k = i
  end function
  function add (l, r) result (o)
    class(t), intent(in) :: l
    class(t), intent(in) :: r
    class(t), allocatable :: o
    allocate (o, source=t(l%i + r%i))
  end function
  function addi (l, r) result (o)
    class(t), intent(in) :: l
    integer, intent(in) :: r
    class(t), allocatable :: o
    allocate (o, source=t(l%i + r))
  end function
  function neg (l) result (o)
    class(t), intent(in) :: l
    type(t) :: o
    o%i = -l%i
  end function
  function g1 (l, k) result (o)
    class(t), intent(in) :: l
    integer, intent(in) :: k
    class(t), allocatable :: o
    allocate (o, source=t(l%i + k))
  end function
  function g2 (l, k) result (o)
    class(t), intent(in) :: l
    real, intent(in) :: k
    type(t) :: o
    o%i = l%i + int (k)
  end function
  function mul (l, r) result (o)
    class(t), intent(in) :: l
    class(t), intent(in) :: r
    type(t) :: o
    o%i = l%i * r%i
  end function
end module

program p
  use m
  implicit none
  integer :: n
  call operators
  call nesting (n)
  if (n /= 3241) stop 4
end program
