/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2" } */

#define M 255

/* x == INT_MIN makes -x undefined, so it is not compared here.  */
__attribute__ ((noipa)) int
idiom (int x)
{
  return (x & ~M) ? ((-x) >> 31 & M) : x;
}

/* The threshold M - 1 the (unsigned) x >= M spelling is folded to.  */
__attribute__ ((noipa)) int
idiom_ge (int x)
{
  return (unsigned) x >= M ? ((-x) >> 31 & M) : x;
}

__attribute__ ((noipa)) int
clamp (int x)
{
  return x < 0 ? 0 : (x > M ? M : x);
}

int
main (void)
{
  for (int i = -1000; i <= 1000; i++)
    if (idiom (i) != clamp (i) || idiom_ge (i) != clamp (i))
      __builtin_abort ();

  int v[] = { __INT_MAX__, __INT_MAX__ - 1, -__INT_MAX__, -__INT_MAX__ + 1 };
  for (unsigned i = 0; i < sizeof v / sizeof v[0]; i++)
    if (idiom (v[i]) != clamp (v[i]) || idiom_ge (v[i]) != clamp (v[i]))
      __builtin_abort ();

  return 0;
}
