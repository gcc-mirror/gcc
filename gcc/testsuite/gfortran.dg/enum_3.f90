! { dg-do compile }
! { dg-additional-options "-std=f2018" }
! Program to test ENUM parsing errors 

program main
  implicit none
  enum, bind (c)
    enumerator :: red, black = 2.2  ! { dg-error "initialized with integer or BOZ expression" }
    enumerator :: blue = "x"        ! { dg-error "initialized with integer or BOZ expression" }
    enumerator :: green = z'00ff00' ! { dg-error "BOZ initializer in ENUM declaration" }
  end enum  ! { dg-error "has no ENUMERATORS" }

end program main
