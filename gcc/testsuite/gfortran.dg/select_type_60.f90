! { dg-do run }
!
! PR 125012
!
module m
  implicit none
  type t
    integer :: i = 0
  contains
    procedure :: add
    generic :: operator(+) => add
    procedure :: self
    procedure :: list
  end type
  type, extends(t) :: u
    real :: x = 0
  end type
  interface make
    procedure make_i, make_r
  end interface
contains
  subroutine kinds
    class(t), allocatable :: a, b
    character(:), allocatable :: s
    allocate (a, source=u(1, 1.0))
    allocate (b, source=u(2, 2.0))
    select type (c => a + b)
    type is (u)
      if (c%i /= 3 .or. c%x /= 3.0) stop 1
    class default
      stop 2
    end select
    select type (c => make (4))
    type is (t)
      if (c%i /= 4) stop 3
    class default
      stop 4
    end select
    select type (c => make (5.0))
    class is (u)
      if (c%x /= 5.0) stop 5
    class default
      stop 6
    end select
    select type (c => a%self ())
    class is (u)
      if (c%x /= 1.0 .or. c%i /= 1) stop 7
    class default
      stop 8
    end select
    select type (c => ptr (a))
    class is (u)
      c%x = 9.0
    end select
    select type (a)
    type is (u)
      if (a%x /= 9.0) stop 9
    end select
    select type (c => chr ('hello'))
    type is (character(*))
      s = c // '!'
    end select
    if (s /= 'hello!') stop 10
    select type (c => mat (2, 3))
    type is (integer)
      if (any (shape (c) /= [2, 3])) stop 11
      if (sum (c(:,2)) /= 14) stop 12
    class default
      stop 13
    end select
    select type (c => a%list (3))
    type is (t)
      if (size (c) /= 3 .or. c(2)%i /= 7) stop 14
    class default
      stop 15
    end select
  end subroutine
  subroutine nesting (k, n)
    integer, intent(in) :: k
    integer, intent(out) :: n
    integer :: l
    n = 0
    lp: do l = 1, 3
      sel: select type (c => get (k))
      class is (u)
        select case (l)
        case (1)
          n = n + int (c%x)
        case (2)
          cycle lp
        case default
          associate (d => make (6))
            select type (d)
            type is (t)
              n = n + 100 * d%i
            end select
          end associate
          exit sel
        end select
        n = n + 1000
      type is (t)
        n = -c%i
        goto 10
      class default
        n = 1 - c%i
10    end select sel
      n = n + 10000
    end do lp
  end subroutine
  function get (k) result (o)
    integer, intent(in) :: k
    class(t), allocatable :: o
    if (k == 1) allocate (o, source=t(7))
    if (k == 2) allocate (o, source=u(7, 8.0))
  end function
  function add (l, r) result (o)
    class(t), intent(in) :: l
    class(t), intent(in) :: r
    class(t), allocatable :: o
    select type (l)
    class is (u)
      select type (r)
      class is (u)
        allocate (o, source=u(l%i + r%i, l%x + r%x))
      end select
    end select
  end function
  function self (l) result (o)
    class(t), intent(in) :: l
    class(t), allocatable :: o
    allocate (o, source=l)
  end function
  function list (l, n) result (o)
    class(t), intent(in) :: l
    integer, intent(in) :: n
    class(t), allocatable :: o(:)
    allocate (o(n), source=t(6 + l%i))
  end function
  function make_i (i) result (o)
    integer, intent(in) :: i
    class(t), allocatable :: o
    allocate (o, source=t(i))
  end function
  function make_r (x) result (o)
    real, intent(in) :: x
    class(t), allocatable :: o
    allocate (o, source=u(0, x))
  end function
  function ptr (a) result (p)
    class(t), target, intent(in) :: a
    class(t), pointer :: p
    p => a
  end function
  function chr (s) result (o)
    character(*), intent(in) :: s
    class(*), allocatable :: o
    allocate (o, source=s)
  end function
  function mat (m, n) result (o)
    integer, intent(in) :: m, n
    class(*), allocatable :: o(:,:)
    integer :: i
    allocate (o, source=reshape ([(2*i, i=1, m*n)], [m, n]))
  end function
end module

program p
  use m
  implicit none
  integer :: n
  call kinds
  call nesting (2, n)
  if (n /= 21608) stop 16
  call nesting (1, n)
  if (n /= 9993) stop 17
end program
