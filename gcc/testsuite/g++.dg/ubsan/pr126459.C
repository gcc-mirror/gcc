// { dg-do run }
// { dg-require-effective-target int32 }
// { dg-options "-Wno-psabi -fsanitize=signed-integer-overflow" }

typedef int V __attribute__((vector_size (4 * sizeof (int))));

__attribute__((noipa)) V
foo (V x)
{
  return x != __INT_MAX__ ? x + 1 : -__INT_MAX__ - 1;
}

int
main ()
{
  V x = { __INT_MAX__, __INT_MAX__, __INT_MAX__, __INT_MAX__ };
  foo (x);
  return 0;
}

// { dg-output "signed integer overflow: 2147483647 \\+ 1 cannot be represented in type 'int'" }
