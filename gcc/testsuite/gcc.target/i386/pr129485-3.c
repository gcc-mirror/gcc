/* PR target/129485 */
/* { dg-do compile { target { lp64 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-options "-O2 -fomit-frame-pointer -masm=att" } */

void
f (void (*fn) (void))
{
  volatile char buf[0x90000000L];
  buf[0] = 0;
  fn ();
}

/* { dg-final { scan-assembler "jmp\[ \t\]+\\*%r" } } */
/* { dg-final { scan-assembler-not "%rbp" } } */
