! { dg-do run }
! PR fortran/128682
!
! Exercise transpose() of array-valued functions of type character
! (TODO: fix remaining ICE triggered by line 87)

program p
  implicit none(type, external)
  character(len=6)   :: blk = 'ab#.#.'
  integer, parameter :: w = 2, h = 3
  integer :: i
  character, allocatable :: ref(:,:)
  ref = transpose (reshape ([(blk(i:i), i=1, len(blk))], [w, h]))
  call show (transpose (reshape ([(blk(i:i), i=1, len(blk))], [w, h])))
  call show (transpose (char1_fixed ()))
  call show (transpose (char1_defer ()))
  call show (transpose (charn_fixed (1)))
  call show (transpose (charn_defer (1)))
  call show (transpose (chard_defer ()))
  call show (transpose (my_reshape ([(blk(i:i), i=1, len(blk))], [w, h])))
  call show1 ([(blk(i:i), i=1, len(blk))])
  call show2 ([(blk(i:i), i=1, len(blk))])
  call show3 ([(blk(i:i), i=1, len(blk))])
  call show4 ([(blk(i:i), i=1, len(blk))]) ! test inactive!
  deallocate (ref)
contains
  ! constant length character, explicit and deferred shape 
  function char1_fixed () result (res)
    character(len=1) :: res(w,h)
    integer :: i
    res = reshape ([(blk(i:i), i=1, len(blk))], [w, h])
  end function

  function char1_defer () result (res)
    character(len=1), allocatable :: res(:,:)
    integer :: i
    res = reshape ([(blk(i:i), i=1, len(blk))], [w, h])
  end function

  ! explicit length character, explicit and deferred shape 
  function charn_fixed (n) result (res)
    integer, intent(in) :: n
    character(len=n)    :: res(w,h)
    integer :: i
    res = reshape ([(blk(i:i), i=1, len(blk))], [w, h])
  end function

  function charn_defer (n) result (res)
    integer, intent(in)           :: n
    character(len=n), allocatable :: res(:,:)
    integer :: i
    res = reshape ([(blk(i:i), i=1, len(blk))], [w, h])
  end function

  ! deferred length character
  function chard_defer () result (res)
    character(len=:), allocatable :: res(:,:)
    integer :: i
    res = reshape ([(blk(i:i), i=1, len(blk))], [w, h])
  end function

  subroutine show1 (arr)
    character(*), intent(in) :: arr(:)
    call show (transpose (reshape (arr, [w, h])))
  end subroutine

  subroutine show3 (arr)
    character(*), intent(in) :: arr(:)
    call show (transpose (my_reshape (arr, [w, h])))
  end subroutine

  function my_reshape (arr, vec) result (res)
    character(*), intent(in) :: arr(:)
    integer,      intent(in) :: vec(:)
    character(len(arr))      :: res(vec(1),vec(2))
    res = reshape (arr, [vec(1),vec(2)])
  end function my_reshape

  subroutine show2 (arr)
    character(*), intent(in) :: arr(:)
    call show (transpose (reshape (arr, [w, h])))
  end subroutine

  subroutine show4 (arr)
    character(*), intent(in) :: arr(:)
!-- the following line does not yet compile:
!   call show (transpose (my_reshape (arr, [w, h]))) ! ICE
  end subroutine

  subroutine show (g)
    character, intent(in) :: g(:, :)
    if (any (g /= ref)) then
       stop 1
       print '(a)', g
    end if
  end subroutine show
end program p
