/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mbmi2 -masm=att" } */
/* { dg-final { scan-assembler-not "bzhi\[^\n\]*\\), %r" } } */
/* { dg-final { scan-assembler-times {\tbzhi\t} 2 } } */

unsigned long long
f1 (long long *a, unsigned int n)
{
  return (*a >> 32) & (unsigned long long) ((1u << n) - 1u);
}

unsigned long long
f2 (int *a, unsigned int n)
{
  return *a & (unsigned long long) ((1u << n) - 1u);
}
