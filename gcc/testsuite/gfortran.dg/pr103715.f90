! { dg-do compile }
! PR fortran/103715 - ICE in gfc_find_gsymbol
!
! valgrind did report an invalid read in check_externals_procedure

program p
  select type (y => g()) ! { dg-error "parse error in SELECT TYPE" }
  end select
  call g()
end
