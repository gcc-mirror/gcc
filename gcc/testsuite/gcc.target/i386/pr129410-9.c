/* PR target/129410 */
/* { dg-do compile { target { lp64 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -mgeneral-regs-only -ffixed-rax -masm=att" } */

__attribute__((no_caller_saved_registers)) void
f (long a)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a));
}

/* { dg-final { scan-assembler-not "%rax" } } */
/* { dg-final { scan-assembler-times "pushq\t%rdi" 2 } } */
