! { dg-do run }
!
! PR 129038

module m
  implicit none
  integer :: x = 42
contains
  function sh(n)
    integer, intent(in) :: n
    integer, allocatable :: sh(:)
    integer i
    allocate (sh(n))
    do concurrent (i=1:n) default(none) shared(sh)
      sh(i) = i
    end do
  end function

  integer function red(n)
    integer, intent(in) :: n
    integer i
    red = 0
    do concurrent (i=1:n) reduce(+:red)
      red = red + i
    end do
  end function

  integer function loc(a)
    integer, intent(out) :: a(:)
    integer i
    loc = 7
    do concurrent (i=1:size(a)) local(loc)
      loc = 2*i
      a(i) = loc
    end do
  end function

  function loci(a)
    integer, intent(out) :: a(:)
    integer loci(2)
    integer i
    loci = [10, 20]
    do concurrent (i=1:size(a)) local_init(loci)
      loci(1) = loci(1) + i
      a(i) = sum (loci)
    end do
  end function

  integer function host(n)
    integer, intent(in) :: n
    host = 0
    call s
  contains
    subroutine s
      integer i
      do concurrent (i=1:n) default(none) reduce(+:host)
        host = host + i
      end do
    end subroutine
  end function

  function ent(a)
    integer, intent(out) :: a(:)
    integer ent, ent2
    integer i
    ent = 5
    do concurrent (i=1:size(a)) local(ent)
      ent = 3*i
      a(i) = ent
    end do
    return
  entry ent2(a)
    ent2 = 0
    do concurrent (i=1:size(a)) default(none) shared(a) reduce(+:ent2)
      a(i) = i
      ent2 = ent2 + i
    end do
  end function

  function eli(a)
    integer, intent(out) :: a(:)
    integer eli
    real eli2
    integer i
    eli = 7
    do concurrent (i=1:size(a)) local_init(eli)
      eli = eli + i
      a(i) = eli
    end do
    return
  entry eli2(a)
    eli2 = 2.5
    do concurrent (i=1:size(a)) local_init(eli2)
      eli2 = eli2 + i
      a(i) = nint (2*eli2)
    end do
  end function

  subroutine modvar(a)
    integer, intent(out) :: a(:)
    integer i
    do concurrent (i=1:size(a)) local(x)
      x = i
      a(i) = x
    end do
  end subroutine

  function er(a) result(y)
    integer, intent(out) :: a(:)
    integer y, z
    integer i
    y = 5
    do concurrent (i=1:size(a)) local(y)
      y = 4*i
      a(i) = y
    end do
    return
  entry er2(a) result(z)
    z = 6
    do concurrent (i=1:size(a)) local_init(z)
      z = z + i
      a(i) = z
    end do
  end function
end module

program p
  use m
  implicit none
  integer a(3), i
  if (any (sh(4) /= [1,2,3,4])) stop 1
  if (red(10) /= 55) stop 2
  if (loc(a) /= 7) stop 3
  if (any (a /= [2,4,6])) stop 4
  if (any (loci(a) /= [10,20])) stop 5
  if (any (a /= [31,32,33])) stop 6
  if (host(4) /= 10) stop 7
  if (ent(a) /= 5) stop 8
  if (any (a /= [3,6,9])) stop 9
  if (ent2(a) /= 6) stop 10
  if (any (a /= [1,2,3])) stop 11
  call modvar(a)
  if (x /= 42) stop 12
  if (any (a /= [1,2,3])) stop 13
  do concurrent (i=1:3) local_init(x)
    x = x + i
    a(i) = x
  end do
  if (x /= 42) stop 14
  if (any (a /= [43,44,45])) stop 15
  if (eli(a) /= 7) stop 16
  if (any (a /= [8,9,10])) stop 17
  if (eli2(a) /= 2.5) stop 18
  if (any (a /= [7,9,11])) stop 19
  if (er(a) /= 5) stop 20
  if (any (a /= [4,8,12])) stop 21
  if (er2(a) /= 6) stop 22
  if (any (a /= [7,8,9])) stop 23
end program
