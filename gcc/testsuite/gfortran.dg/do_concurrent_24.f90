! { dg-do run }
!
! PR 129038

module m
  implicit none
contains
  function array_result (n)
    integer :: n
    integer :: array_result(n)
    array_result = 1
    call inner
  contains
    subroutine inner
      integer :: i
      do concurrent (i = 1:2) local_init(array_result)
        if (any (array_result /= 1)) error stop 17
        array_result = i
      end do
      array_result(n) = 2
    end subroutine
  end function

  pure subroutine check_len (x, l, v)
    character(len=*), intent(in) :: x(:)
    integer, intent(in) :: l
    character(len=*), intent(in) :: v
    if (len (x) /= l .or. x(1) /= v) error stop 18
  end subroutine

  pure subroutine check_explicit (x, l, v)
    character(len=*), intent(in) :: x(2)
    integer, intent(in) :: l
    character(len=*), intent(in) :: v
    if (len (x) /= l .or. x(2) /= v) error stop 19
  end subroutine
end module

subroutine char_dummy (s, n)
  integer :: n
  character(len=n) :: s
  s = 'abc'
  call inner
  if (s /= 'abc') stop 1
contains
  subroutine inner
    integer :: i
    do concurrent (i = 1:3) local_init(s)
      if (s /= 'abc' .or. len (s) /= 3) error stop 2
      s = 'x'
    end do
  end subroutine
end subroutine

subroutine array_dummy (a, n, m)
  integer :: n, m
  real :: a(n,m)
  a = 3.0
  call inner
  if (any (a /= 3.0)) stop 3
contains
  subroutine inner
    integer :: i
    do concurrent (i = 1:3) local_init(a)
      if (any (a /= 3.0) .or. size (a, 2) /= m) error stop 4
      a = i
    end do
  end subroutine
end subroutine

function char_result (n)
  integer :: n
  character(len=n) :: char_result
  char_result = 'abc'
  call inner
contains
  subroutine inner
    integer :: i
    do concurrent (i = 1:3) local_init(char_result)
      if (char_result /= 'abc') error stop 5
      char_result = 'x'
    end do
  end subroutine
end function

function host_result (n)
  integer :: n
  character(len=n) :: host_result
  call inner
contains
  subroutine inner
    host_result = 'c'
  end subroutine
end function

recursive pure function recur (depth) result (r)
  integer, intent(in) :: depth
  integer :: r, i
  integer :: x(20000)
  r = 0
  do concurrent (i = 1:1) local(x)
    x(1) = depth
    if (depth < 2) r = r + recur (depth + 1)
    if (x(1) /= depth) r = r + 100
  end do
end function

subroutine deferred_dummy (q)
  character(len=:), pointer :: q
  character(len=2), target, save :: t2 = 'xy'
  integer :: i
  do concurrent (i = 1:2) local(q)
    q => t2
  end do
  if (len (q) /= 5) stop 6
  call inner
  if (len (q) /= 5) stop 7
contains
  subroutine inner
    integer :: i
    do concurrent (i = 1:2) local_init(q)
      if (len (q) /= 5) error stop 8
      q => t2
    end do
  end subroutine
end subroutine

program main
  use m
  implicit none
  interface
    subroutine char_dummy (s, n)
      integer :: n
      character(len=n) :: s
    end subroutine
    subroutine array_dummy (a, n, m)
      integer :: n, m
      real :: a(n,m)
    end subroutine
    function char_result (n)
      integer :: n
      character(len=n) :: char_result
    end function
    function host_result (n)
      integer :: n
      character(len=n) :: host_result
    end function
    recursive pure function recur (depth) result (r)
      integer, intent(in) :: depth
      integer :: r
    end function
    subroutine deferred_dummy (q)
      character(len=:), pointer :: q
    end subroutine
  end interface
  character(len=3) :: c
  real :: a(3,4)
  integer :: a3(3)
  character(len=:), pointer :: q, w
  character(len=:), pointer :: qa(:)
  character(len=:), pointer, contiguous :: qc(:)
  character(len=2), target :: t2a(3) = ['xx', 'yy', 'zz']
  character(len=5), target :: t5 = 'abcde'
  character(len=2), target :: t2 = 'xy'
  character(len=4), target :: t4(3) = ['aaaa', 'bbbb', 'cccc']
  integer :: i

  call char_dummy (c, 3)
  call array_dummy (a, 3, 4)
  if (char_result (3) /= 'abc') stop 9
  if (host_result (3) /= 'c') stop 10
  if (recur (1) /= 0) stop 11

  q => t5
  call deferred_dummy (q)

  w => t5
  do concurrent (i = 1:2) local(q)
    q => t2
    w => t2
  end do
  if (len (q) /= 5 .or. q /= 'abcde' .or. len (w) /= 2) stop 12
  do concurrent (i = 1:2) local_init(q)
    if (len (q) /= 5 .or. q /= 'abcde') error stop 13
    q => t2
  end do
  if (len (q) /= 5) stop 14

  qa => t4
  do concurrent (i = 1:2) local_init(qa)
    if (len (qa) /= 4 .or. qa(2) /= 'bbbb') error stop 15
    qa => t4(2:3)(1:2)
  end do
  if (len (qa) /= 4 .or. size (qa) /= 3) stop 16

  do concurrent (i = 1:1) local(qa)
    qa => t2a
    call check_len (qa(2:3), 2, 'yy')
  end do
  if (len (qa) /= 4) stop 20
  qc => t4
  do concurrent (i = 1:1) local(qc)
    qc => t2a
    call check_explicit (qc, 2, 'yy')
  end do
  if (len (qc) /= 4) stop 21

  a3 = array_result (3)
  if (any (a3 /= [1, 1, 2])) stop 22
end program
