// { dg-options "-O2" }

#include <arm_sme.h>

#pragma GCC target "+sme2+sme-f64f64"

// PR target/129571
// Strided colors used to be allocated as if they were consecutive, so they
// could overlap other colors.

#define INL static inline __attribute__((always_inline))

/* Tile numbers must be literals; with a constant T these switches fold
   away after inlining.  */
INL void
mopa (int t, svbool_t p, svfloat64_t a, svfloat64_t b)
  __arm_streaming __arm_inout("za")
{
  switch (t)
    {
    case 0: svmopa_za64_m (0, p, p, a, b); break;
    case 1: svmopa_za64_m (1, p, p, a, b); break;
    case 2: svmopa_za64_m (2, p, p, a, b); break;
    case 3: svmopa_za64_m (3, p, p, a, b); break;
    case 4: svmopa_za64_m (4, p, p, a, b); break;
    case 5: svmopa_za64_m (5, p, p, a, b); break;
    case 6: svmopa_za64_m (6, p, p, a, b); break;
    case 7: svmopa_za64_m (7, p, p, a, b); break;
    }
}

INL svfloat64x4_t
rdh4 (int t) __arm_streaming __arm_in("za")
{
  switch (t)
    {
    case 0: return svread_hor_za64_f64_vg4 (0, 0);
    case 1: return svread_hor_za64_f64_vg4 (1, 0);
    case 2: return svread_hor_za64_f64_vg4 (2, 0);
    case 3: return svread_hor_za64_f64_vg4 (3, 0);
    case 4: return svread_hor_za64_f64_vg4 (4, 0);
    case 5: return svread_hor_za64_f64_vg4 (5, 0);
    case 6: return svread_hor_za64_f64_vg4 (6, 0);
    default: return svread_hor_za64_f64_vg4 (7, 0);
    }
}

INL svfloat64_t
get4 (svfloat64x4_t v, int i) __arm_streaming
{
  switch (i)
    {
    case 0: return svget4 (v, 0);
    case 1: return svget4 (v, 1);
    case 2: return svget4 (v, 2);
    default: return svget4 (v, 3);
    }
}

/* ZA tile p*4+q = a[p] (outer product) b[q]: two rows of four tiles.
   Then store slices 0..3 of each row of tiles to rows p*8..p*8+3 of c,
   32 columns each: column block q of a row comes from tile p*4+q.  */
void
test (const double *a, const double *b, double *c, long ld, int n)
  __arm_streaming __arm_inout("za")
{
  svbool_t pt = svptrue_b64 ();
  svfloat64x4_t b0 = svld1_x4 (svptrue_c64 (), b);
  for (int p = 0; p < 2; p++)
    {
      svfloat64_t av = svld1 (pt, a + p * 8);
      for (int q = 0; q < 4; q++)
	mopa (p * 4 + q, pt, av, get4 (b0, q));
    }
  for (int p = 0; p < 2; p++)
    {
      double *row = c + p * 8 * ld;
      int t = p * 4;
      svfloat64x4_t q0 = rdh4 (t), q1 = rdh4 (t + 1);
      svfloat64x4_t q2 = rdh4 (t + 2), q3 = rdh4 (t + 3);
#pragma GCC unroll 8
      for (int u = 0; u < 4; u++)
	{
	  svfloat64x4_t v = svcreate4 (get4 (q0, u), get4 (q1, u),
				       get4 (q2, u), get4 (q3, u));
	  if (n >= 32)
	    svst1 (svwhilelt_c64 ((int64_t) 0, (int64_t) n, 4), row + u * ld, v);
	}
    }
}
