/* { dg-do compile { target { { ! ia32 } && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-options "-O2 -mapx-features=ppx -mtune-ctrl=prologue_using_move" } */

/* The prologue saves the registers with mov, so the epilogue must not
   restore them with popp.  SEH targets always save the registers with
   push.  */

extern int bar (int);

int
foo (int a, int b)
{
  int x = bar (a);
  int y = bar (b);
  return x + y;
}

/* { dg-final { scan-assembler-not "pushp" } } */
/* { dg-final { scan-assembler-not "popp" } } */
