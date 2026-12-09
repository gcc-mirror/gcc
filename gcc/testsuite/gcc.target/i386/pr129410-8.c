/* PR target/129410 */
/* { dg-do compile { target { { x86_64-*-mingw* x86_64-*-cygwin* } && { ! ia32 } } } } */
/* { dg-options "-O2 -fstack-check -mgeneral-regs-only" } */

__attribute__((no_caller_saved_registers)) void
f (long a) /* { dg-message "sorry, unimplemented: no scratch register available for stack probing" } */
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a));
}
