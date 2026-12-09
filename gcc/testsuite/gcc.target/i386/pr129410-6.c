/* PR target/129410 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target maybe_x32 } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -mx32 -fstack-clash-protection -mgeneral-regs-only -masm=att" } */

__attribute__((no_caller_saved_registers)) void
f (int a)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a));
}

/* { dg-final { scan-assembler-times "pushq\t%rdi" 2 } } */
