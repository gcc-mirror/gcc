/* { dg-do compile } */
/* { dg-options "-O2 -march=z15" } */

/* { dg-final { scan-assembler-times "\tncgrk\t" 2 } } */
/* { dg-final { scan-assembler-times "\tocgrk\t" 2 } } */
/* { dg-final { scan-assembler-times "\tnxgrk\t" 1 } } */
/* { dg-final { scan-assembler-times "\tncrk\t" 2 } } */
/* { dg-final { scan-assembler-times "\tocrk\t" 2 } } */
/* { dg-final { scan-assembler-times "\tnxrk\t" 1 } } */

/* None of the functions should need an explicit compare.  */
/* { dg-final { scan-assembler-not "\tcghi\t" } } */
/* { dg-final { scan-assembler-not "\tchi\t" } } */
/* { dg-final { scan-assembler-not "\tcgije\t" } } */
/* { dg-final { scan-assembler-not "\tcije\t" } } */

/* Previously s390_canonicalize_comparison() didn't come up with canonical RTL
   leading to missed optimizations.  Verify that e.g. (not (not x)) is
   simplified, now.  */

int
test_ior_not_di (long long a, long long b)
{
  return (a | ~b) == -1 ? 23 : 42;
}

int
test_and_not_di (long long a, long long b)
{
  return (a & ~b) == -1 ? 23 : 42;
}

int
test_nxor_di (long long a, long long b)
{
  return ~a == b ? 23 : 42;
}

int
test_ior_not_si (int a, int b)
{
  return (a | ~b) == -1 ? 23 : 42;
}

int
test_and_not_si (int a, int b)
{
  return (a & ~b) == -1 ? 23 : 42;
}

int
test_nxor_si (int a, int b)
{
  return ~a == b ? 23 : 42;
}

int
test_not_ior_di (long long a, long long b)
{
  return (~a | b) == -1 ? 23 : 42;
}

int
test_not_and_di (long long a, long long b)
{
  return (~a & b) == -1 ? 23 : 42;
}

int
test_not_ior_si (int a, int b)
{
  return (~a | b) == -1 ? 23 : 42;
}

int
test_not_and_si (int a, int b)
{
  return (~a & b) == -1 ? 23 : 42;
}
