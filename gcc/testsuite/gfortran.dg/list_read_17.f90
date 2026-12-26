! { dg-do run }
program list_read_17
  implicit none

  ! A semicolon is a value separator only with DECIMAL='COMMA', and a comma
  ! only with DECIMAL='POINT' (F2023 13.10.2), also after a blank.
  call check ('point', '1,2', .true.)
  call check ('point', '1 ,2', .true.)
  call check ('point', '1;2', .false.)
  call check ('point', '1 ;2', .false.)
  call check ('comma', '1;2', .true.)
  call check ('comma', '1 ;2', .true.)
  call check ('comma', '1,2', .false.)
  call check ('comma', '1 ,2', .false.)

  call check_logical ('point', 'true ,false', .true.)
  call check_logical ('point', 'true;false', .false.)
  call check_logical ('point', 'true ;false', .false.)
  call check_logical ('comma', 'true ;false', .true.)
  call check_logical ('comma', 'true,false', .false.)
  call check_logical ('comma', 'true ,false', .false.)

  ! The comma is the decimal symbol of the second value.
  call check_real ('comma', '1,5 ,5')
  call check_real ('point', '1.5 .5')
contains
  subroutine check (dec, s, valid)
    character(*), intent(in) :: dec, s
    logical, intent(in) :: valid
    integer :: i(2), k, n, ios
    character(40) :: nml
    namelist /nm/ k, n
    i = 0
    read (s, *, decimal=dec, iostat=ios) i
    if (valid .neqv. ios == 0) stop 1
    if (valid .and. any (i /= [1, 2])) stop 2

    ! The separator is not needed when no other item is read.
    if (index (s, ' ') /= 0) then
      read (s, *, decimal=dec, iostat=ios) k
      if (ios /= 0 .or. k /= 1) stop 3
    end if

    k = 0
    n = 0
    nml = '&nm k = ' // s(1:len (s) - 1) // ' n = 2 /'
    read (nml, nml=nm, decimal=dec, iostat=ios)
    if (valid .neqv. ios == 0) stop 4
    if (valid .and. (k /= 1 .or. n /= 2)) stop 5
  end subroutine
  subroutine check_logical (dec, s, valid)
    character(*), intent(in) :: dec, s
    logical, intent(in) :: valid
    logical :: l(2)
    integer :: ios
    l = [.false., .true.]
    read (s, *, decimal=dec, iostat=ios) l
    if (valid .neqv. ios == 0) stop 6
    if (valid .and. (.not. l(1) .or. l(2))) stop 7
  end subroutine
  subroutine check_real (dec, s)
    character(*), intent(in) :: dec, s
    real :: r(2)
    integer :: ios
    r = 0
    read (s, *, decimal=dec, iostat=ios) r
    if (ios /= 0) stop 8
    if (any (r /= [1.5, 0.5])) stop 9
  end subroutine
end program
