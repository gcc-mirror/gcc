/* PR target/129410 */
/* { dg-do compile { target { ia32 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -ffixed-eax -masm=att" } */

__attribute__((fastcall)) void
f (int a, int b)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a), "r" (b));
}

/* { dg-final { scan-assembler-not "%eax" } } */
