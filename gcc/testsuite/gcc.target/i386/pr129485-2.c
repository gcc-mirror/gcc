/* PR target/129485 */
/* { dg-do compile { target lp64 } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -mgeneral-regs-only -masm=att" } */

__attribute__((no_caller_saved_registers)) void
f (void)
{
  char buf[0x90000000L];
  asm volatile ("" : : "m" (buf));
}

/* { dg-final { scan-assembler-not "%r11" } } */
