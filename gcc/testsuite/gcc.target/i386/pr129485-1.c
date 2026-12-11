/* PR target/129485 */
/* { dg-do compile { target lp64 } } */
/* { dg-options "-O2 -ffixed-r11 -masm=att" } */

void
f (void)
{
  char buf[0x90000000L];
  asm volatile ("" : : "m" (buf));
}

/* { dg-final { scan-assembler-not "%r11" } } */
