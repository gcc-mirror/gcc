/* PR target/129410 */
/* { dg-do compile { target { ia32 && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-require-effective-target cfi } */
/* { dg-options "-O2 -fstack-clash-protection -fasynchronous-unwind-tables" } */

__attribute__((regparm(3))) void
f (int a, int b, int c)
{
  char buf[200000];
  asm volatile ("" : : "m" (buf), "r" (a), "r" (b), "r" (c));
}

/* { dg-final { scan-assembler-not "\\.cfi_offset 0," } } */
