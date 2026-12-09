/* PR target/129410 */
/* { dg-do compile { target { ! { *-*-mingw* *-*-cygwin* } } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -mgeneral-regs-only" } */

__attribute__((no_caller_saved_registers)) void
f (void) /* { dg-message "sorry, unimplemented: no scratch register available for stack probing" } */
{
  char buf[200000];
  asm volatile ("" : : "m" (buf));
}
