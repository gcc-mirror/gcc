! { dg-do run }
program list_read_16
  implicit none

  ! Characters after T or F, up to a separator, are ignored.
  call check ('true false', 'TF')
  call check ('true,false', 'TF')
  call check ('true ,false', 'TF')
  call check ('true , false', 'TF')
  call check ('tr= f', 'TF')
  call check ('tr(1) f=', 'TF')
  call check ('t' // repeat ('x', 400) // ' f' // repeat ('x', 400), 'TF')
  call check ('2*true', 'TT')

  ! Null values and a slash after a value.
  call check ('true,,', 'T-')
  call check ('true/ false', 'T-')
  call check ('true / false', 'T-')
  call check (',false', '-F')
contains
  ! A null value ('-') leaves the item as it was.
  subroutine check (s, want)
    character(*), intent(in) :: s, want
    logical :: a(2), b(2)
    integer :: i, ios
    character(2) :: got
    a = .true.
    b = .false.
    read (s, *, iostat=ios) a
    if (ios /= 0) stop 1
    read (s, *, iostat=ios) b
    if (ios /= 0) stop 2
    do i = 1, 2
      got(i:i) = merge (merge ('T', 'F', a(i)), '-', a(i) .eqv. b(i))
    end do
    if (got /= want) then
      print *, s(1:min (len (s), 30)), ' want ', want, ' got ', got
      stop 3
    end if
  end subroutine
end program
