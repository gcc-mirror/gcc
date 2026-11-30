/* Runtime check of double-word three-way comparisons (TImode on 64-bit,
   DImode on 32-bit): signed and unsigned, result used as a value and in
   comparisons, across word-boundary and sign-bit corner cases.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#ifdef __SIZEOF_INT128__
typedef __int128 S;
typedef unsigned __int128 U;
#else
typedef long long S;
typedef unsigned long long U;
#endif

#define HALF (sizeof (U) * 4)
#define BITS (sizeof (U) * 8)

__attribute__((noipa)) int
sval (S a, S b) { return a < b ? -1 : a > b ? 1 : 0; }
__attribute__((noipa)) int
uval (U a, U b) { return a < b ? -1 : a > b ? 1 : 0; }
__attribute__((noipa)) int
sval2 (S a, S b) { if (a == b) return 0; if (a < b) return -1; return 1; }
__attribute__((noipa)) int
uval2 (U a, U b) { if (a == b) return 0; if (a < b) return -1; return 1; }
__attribute__((noipa)) int
slt (S a, S b) { return (a < b ? -1 : a > b ? 1 : 0) < 0; }
__attribute__((noipa)) int
ugt (U a, U b) { return (a < b ? -1 : a > b ? 1 : 0) > 0; }

int
main (void)
{
  /* Strictly ascending as unsigned values.  */
  U uv[] = { 0, 1, 2,
	     ((U) 1 << (HALF - 1)) - 1, (U) 1 << (HALF - 1),
	     ((U) 1 << HALF) - 1, (U) 1 << HALF, ((U) 1 << HALF) + 1,
	     ((U) 1 << HALF) | ((U) 1 << (HALF - 1)),
	     ((U) 1 << (BITS - 1)) - 1, (U) 1 << (BITS - 1),
	     ((U) 1 << (BITS - 1)) + 1,
	     ((U) 1 << (BITS - 1)) | ((U) 1 << HALF),
	     (U) -2, (U) -1 };
  int n = sizeof uv / sizeof uv[0];
  /* Strictly ascending as signed values: the top half of the unsigned list
     (values with the sign bit set) comes first.  */
  S sv[sizeof uv / sizeof uv[0]];
  int neg = 0;
  for (int i = 0; i < n; i++)
    if ((S) uv[i] < 0)
      neg++;
  for (int i = 0; i < n; i++)
    sv[(i + neg) % n] = (S) uv[i];

  for (int i = 0; i < n; i++)
    {
      if (sval (sv[i], sv[i]) != 0 || uval (uv[i], uv[i]) != 0
	  || sval2 (sv[i], sv[i]) != 0 || uval2 (uv[i], uv[i]) != 0
	  || slt (sv[i], sv[i]) != 0 || ugt (uv[i], uv[i]) != 0)
	__builtin_abort ();
      for (int j = i + 1; j < n; j++)
	{
	  if (sval (sv[i], sv[j]) != -1 || sval (sv[j], sv[i]) != 1
	      || sval2 (sv[i], sv[j]) != -1 || sval2 (sv[j], sv[i]) != 1
	      || slt (sv[i], sv[j]) != 1 || slt (sv[j], sv[i]) != 0)
	    __builtin_abort ();
	  if (uval (uv[i], uv[j]) != -1 || uval (uv[j], uv[i]) != 1
	      || uval2 (uv[i], uv[j]) != -1 || uval2 (uv[j], uv[i]) != 1
	      || ugt (uv[i], uv[j]) != 0 || ugt (uv[j], uv[i]) != 1)
	    __builtin_abort ();
	}
    }
  return 0;
}
