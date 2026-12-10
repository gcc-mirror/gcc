/* PR target/129487 */
/* { dg-do compile { target { { ! ia32 } && *-*-solaris2* } } } */
/* { dg-options "-O2 -fstack-check -mgeneral-regs-only -masm=att" } */

__attribute__((no_caller_saved_registers)) void
f (long a)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a));
}

/* { dg-final { scan-assembler "movq\t\\\$-4088, %rdi" } } */
/* { dg-final { scan-assembler "cmpq\t\\\$-196600, %rdi" } } */
