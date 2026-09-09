/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2" } */

/* The complement spelling is defined for every x, including the minimum.  */

#define M 1023

__attribute__ ((noipa)) int
idiom (int x)
{
  return (x & ~M) ? ((~x) >> 31 & M) : x;
}

__attribute__ ((noipa)) int
idiom_ge (int x)
{
  return (unsigned) x >= M ? ((~x) >> 31 & M) : x;
}

__attribute__ ((noipa)) unsigned
idiom_unsigned (int x)
{
  return (unsigned) x > M ? ((~x) >> 31 & M) : x;
}

__attribute__ ((noipa)) int
clamp (int x)
{
  return x < 0 ? 0 : (x > M ? M : x);
}

int
main (void)
{
  for (int i = -3000; i <= 3000; i++)
    if (idiom (i) != clamp (i) || idiom_ge (i) != clamp (i)
	|| idiom_unsigned (i) != (unsigned) clamp (i))
      __builtin_abort ();

  int v[] = { __INT_MAX__, __INT_MAX__ - 1, -__INT_MAX__, -__INT_MAX__ - 1 };
  for (unsigned i = 0; i < sizeof v / sizeof v[0]; i++)
    if (idiom (v[i]) != clamp (v[i]) || idiom_ge (v[i]) != clamp (v[i])
	|| idiom_unsigned (v[i]) != (unsigned) clamp (v[i]))
      __builtin_abort ();

  return 0;
}
