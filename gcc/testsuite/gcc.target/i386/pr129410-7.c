/* PR target/129410 */
/* { dg-do compile { target { { ! ia32 } && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-require-effective-target cfi } */
/* { dg-options "-O2 -fstack-clash-protection -mgeneral-regs-only -fasynchronous-unwind-tables" } */

__attribute__((no_caller_saved_registers)) void
f (long a)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a));
}

__attribute__((no_caller_saved_registers)) void
g (long a)
{
  char buf[200000] __attribute__((aligned (64)));
  asm volatile ("" : : "m" (buf), "r" (a));
}

/* { dg-final { scan-assembler-times "\\.cfi_offset 5," 2 } } */
