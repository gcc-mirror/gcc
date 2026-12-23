// PR tree-optimization/129828
// { dg-do run }
// { dg-options "-O2 -fstrict-enums" }

// The sum and the difference of two enumerators need not be values of
// the enumeration, so the operation must not be narrowed to its type.

enum E { A, B = 3 };

__attribute__((noipa)) bool
add (E a, E b)
{
  unsigned long c = (unsigned long) a + (unsigned long) b;
  unsigned long m = c & 0xffffffff;
  return m > 3;
}

__attribute__((noipa)) bool
sub (E a, E b)
{
  unsigned long c = (unsigned long) a - (unsigned long) b;
  unsigned long m = c & 0xffffffff;
  return m > 3;
}

int
main ()
{
  if (!add (B, B))
    __builtin_abort ();
  if (!sub (A, B))
    __builtin_abort ();
}
