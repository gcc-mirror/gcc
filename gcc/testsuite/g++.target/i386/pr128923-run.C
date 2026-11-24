/* PR target/128923 */
/* { dg-do run { target { ! ia32 } } } */
/* { dg-options "-O2 -Wno-psabi" } */
/* { dg-require-effective-target fenv_exceptions } */

#include <fenv.h>

typedef float v2sf __attribute__((vector_size (8)));
typedef float v4sf __attribute__((vector_size (16)));
typedef int v2si __attribute__((vector_size (8)));

#define NOIPA __attribute__((noipa))

NOIPA v2sf max1 (v2sf a, v2sf b) { return a > b ? a : b; }
NOIPA v2sf max2 (v2sf a, v2sf b) { return a < b ? b : a; }
NOIPA v2sf min1 (v2sf a, v2sf b) { return a < b ? a : b; }
NOIPA v2sf min2 (v2sf a, v2sf b) { return a > b ? b : a; }
NOIPA v2sf relu (v2sf a) { v2sf z = {}; return a > z ? a : z; }
NOIPA v2sf relu2 (v2sf a) { v2sf z = {}; return a > z ? z : a; }
NOIPA v2sf cst1 (v2sf a, v2sf b) { v2sf c = { 1.0f, 2.0f }; return a > b ? c : b; }
NOIPA v2sf cst2 (v2sf a, v2sf b)
{
  v2sf c = { 1.0f, 2.0f }, d = { 3.0f, 4.0f };
  return a > b ? c : d;
}
NOIPA v2sf cst3 (v2sf a, v2sf b) { v2sf c = { 1.0f, 2.0f }; return a > b ? b : c; }
NOIPA v2sf sel (v2sf a, v2sf b, v2sf c, v2sf d) { return a > b ? c : d; }
NOIPA v2sf isel (v2si m, v2sf c, v2sf d) { return m != 0 ? c : d; }
NOIPA v2sf
clamp (v2sf x, v2sf lo, v2sf hi)
{
  v2sf t = x > lo ? x : lo;
  return hi < t ? hi : t;
}

/* Pass the low half of X and Y in an xmm register whose upper half
   holds NaNs.  */
NOIPA v2sf
max_upper_nan (v4sf x, v4sf y)
{
  return max1 (__builtin_shufflevector (x, x, 0, 1),
	       __builtin_shufflevector (y, y, 0, 1));
}

static const float vals[]
  = { 0.0f, -0.0f, 1.0f, -1.0f, 2.0f, 3.5f, -7.0f, __builtin_nanf (""),
      -__builtin_nanf (""), __builtin_inff (), -__builtin_inff (), 1e-40f };
#define N (int) (sizeof (vals) / sizeof (vals[0]))

static void
check (v2sf r, float e0, float e1)
{
  if (__builtin_memcmp (&r[0], &e0, sizeof (float))
      || __builtin_memcmp (&r[1], &e1, sizeof (float)))
    __builtin_abort ();
}

#define SEL(c, t, f) ((c) ? (t) : (f))

int
main ()
{
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      {
	float a0 = vals[i], a1 = vals[j];
	float b0 = vals[(i + 3) % N], b1 = vals[(j * 5 + 1) % N];
	v2sf a = { a0, a1 }, b = { b0, b1 };
	v2sf c = { 10.0f + i, 20.0f + j }, d = { -10.0f - i, -20.0f - j };
	v2si m = { i & 1, j & 2 };
	float t0 = SEL (a0 > b0, a0, b0), t1 = SEL (a1 > b1, a1, b1);

	check (max1 (a, b), t0, t1);
	check (max2 (a, b), SEL (a0 < b0, b0, a0), SEL (a1 < b1, b1, a1));
	check (min1 (a, b), SEL (a0 < b0, a0, b0), SEL (a1 < b1, a1, b1));
	check (min2 (a, b), SEL (a0 > b0, b0, a0), SEL (a1 > b1, b1, a1));
	check (relu (a), SEL (a0 > 0, a0, 0.0f), SEL (a1 > 0, a1, 0.0f));
	check (relu2 (a), SEL (a0 > 0, 0.0f, a0), SEL (a1 > 0, 0.0f, a1));
	check (cst1 (a, b), SEL (a0 > b0, 1.0f, b0), SEL (a1 > b1, 2.0f, b1));
	check (cst2 (a, b), SEL (a0 > b0, 1.0f, 3.0f),
	       SEL (a1 > b1, 2.0f, 4.0f));
	check (cst3 (a, b), SEL (a0 > b0, b0, 1.0f), SEL (a1 > b1, b1, 2.0f));
	check (sel (a, b, c, d), SEL (a0 > b0, c[0], d[0]),
	       SEL (a1 > b1, c[1], d[1]));
	check (isel (m, c, d), SEL (m[0], c[0], d[0]), SEL (m[1], c[1], d[1]));
	check (clamp (a, b, c), SEL (c[0] < t0, c[0], t0),
	       SEL (c[1] < t1, c[1], t1));
      }

  /* With -ftrapping-math the NaNs in the upper half must not reach the
     comparison or the min/max.  */
  v4sf x = { 1.0f, 2.0f, __builtin_nanf (""), __builtin_nanf ("") };
  v4sf y = { 3.0f, 0.0f, __builtin_nanf (""), __builtin_nanf ("") };
  feclearexcept (FE_ALL_EXCEPT);
  v2sf r = max_upper_nan (x, y);
  if (fetestexcept (FE_INVALID))
    __builtin_abort ();
  check (r, 3.0f, 2.0f);
  return 0;
}
