/* PR tree-optimization/126626 */
/* { dg-do run } */
/* { dg-additional-options "-fwrapv" } */

/* Runtime check of (x & -x) {==,!=} CST folding.  -fwrapv makes
   -INT_MIN well defined.  */

#define F(T, NAME, CST)							\
  __attribute__((noipa)) _Bool NAME##_eq (T x)				\
  { return (x & -x) == (CST); }						\
  __attribute__((noipa)) _Bool NAME##_ne (T x)				\
  { return (x & -x) != (CST); }						\
  __attribute__((noipa)) _Bool NAME##_eq_ref (T x)			\
  { volatile T t = x & -x; return t == (CST); }				\
  __attribute__((noipa)) _Bool NAME##_ne_ref (T x)			\
  { volatile T t = x & -x; return t != (CST); }

#define CHECK(NAME, X)							\
  do {									\
    if (NAME##_eq (X) != NAME##_eq_ref (X)) __builtin_abort ();		\
    if (NAME##_ne (X) != NAME##_ne_ref (X)) __builtin_abort ();		\
  } while (0)

F (unsigned int, ui0, 0u)
F (unsigned int, ui1, 1u)
F (unsigned int, ui16, 16u)
F (unsigned int, uitop, 0x80000000u)
F (unsigned int, ui12, 12u)
F (unsigned int, uimax, 0xffffffffu)
F (int, si0, 0)
F (int, si1, 1)
F (int, si16, 16)
F (int, simin, -2147483647 - 1)
F (int, sim5, -5)
F (int, si12, 12)
F (int, sim1, -1)
F (unsigned long long, ul0, 0ull)
F (unsigned long long, ul1, 1ull)
F (unsigned long long, ul64, 1ull << 40)
F (unsigned long long, ultop, 1ull << 63)
F (unsigned long long, ul12, 12ull)
F (long long, sl0, 0ll)
F (long long, sl1, 1ll)
F (long long, sl64, 1ll << 40)
F (long long, slmin, -9223372036854775807ll - 1)
F (long long, slm6, -6ll)
F (long long, sl12, 12ll)

int
main ()
{
  for (int i = 0; i < 64; i++)
    for (int d = -2; d <= 2; d++)
      for (int neg = 0; neg < 2; neg++)
	{
	  unsigned long long ull = (1ull << i) + d;
	  if (neg)
	    ull = 0ull - ull;
	  long long sll = (long long) ull;
	  unsigned int u = (unsigned int) ull;
	  int s = (int) u;
	  CHECK (ui0, u); CHECK (ui1, u); CHECK (ui16, u);
	  CHECK (uitop, u); CHECK (ui12, u); CHECK (uimax, u);
	  CHECK (si0, s); CHECK (si1, s); CHECK (si16, s);
	  CHECK (simin, s); CHECK (sim5, s); CHECK (si12, s);
	  CHECK (sim1, s);
	  CHECK (ul0, ull); CHECK (ul1, ull); CHECK (ul64, ull);
	  CHECK (ultop, ull); CHECK (ul12, ull);
	  CHECK (sl0, sll); CHECK (sl1, sll); CHECK (sl64, sll);
	  CHECK (slmin, sll); CHECK (slm6, sll); CHECK (sl12, sll);
	}
  return 0;
}
