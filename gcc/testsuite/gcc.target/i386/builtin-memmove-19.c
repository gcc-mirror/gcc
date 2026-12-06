/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mno-avx -mtune=generic -masm=att" } */
/* { dg-final { scan-assembler "cmp\[lq\]\[ \\t\]+\\\$128, %" } } */

void
foo (char *d, const char *s, unsigned long n)
{
  if (n < 100 || n > (1UL << 30) + 1)
    __builtin_memmove (d, s, n);
}
