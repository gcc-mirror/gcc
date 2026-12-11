/* PR target/129485 */
/* { dg-do compile { target { lp64 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-options "-O2 -ffixed-r11" } */

void
f (void) /* { dg-message "sorry, unimplemented: stack frame too large" } */
{
  char buf[0x20000000000L];
  asm volatile ("" : : "m" (buf));
}
