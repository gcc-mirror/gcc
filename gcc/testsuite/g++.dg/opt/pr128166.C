// PR tree-optimization/128166
// { dg-do run }
// { dg-options "-O2 -fstrict-enums" }

// The product of an enumerator and a constant need not be a value of
// the enumeration, so the multiplication must not be narrowed to it.

enum E { A, B = 3 };

__attribute__((noipa)) unsigned long
f (E a)
{
  unsigned long c = (unsigned long) a * 3;
  unsigned long m = c & 0xffffffff;
  return m % 5;
}

int
main ()
{
  if (f (B) != 4)
    __builtin_abort ();
}
