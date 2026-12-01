/* { dg-do run { target float16 } } */
/* { dg-options "-O2" } */

/* Verify that conversions from _Decimal32 and _Decimal64 to _Float16 are
   correctly rounded, i.e., that they do not suffer from double rounding.

   A _Decimal64 value need not be exactly representable in binary64.  If it
   lies very close to, but not on, a midpoint between two _Float16 values,
   then rounding to binary64 first may land exactly on the midpoint and the
   subsequent rounding to _Float16 may resolve this tie in the wrong
   direction.  The same holds for _Decimal32 and binary32.

   Converting via the next wider binary type, i.e., _Decimal32 via binary64
   and _Decimal64 via binary128, solves this.  A decimal value which is not
   exactly a midpoint is still at least about 1 / (10^P * 2^25) away from it
   relative to its magnitude, where P is the number of decimal digits (7 or
   16).  The wider type has so many more significand bits that its rounding
   error is far smaller than this distance, so the first rounding can never
   land on a midpoint and the second rounding sees the same side as the
   exact value.  */

#include <assert.h>

[[gnu::noipa]] _Float16
truncatesdhf (_Decimal32 x)
{
  return x;
}

[[gnu::noipa]] _Float16
truncateddhf (_Decimal64 x)
{
  return x;
}

[[gnu::noipa]] unsigned short
bits (_Float16 x)
{
  unsigned short r;
  __builtin_memcpy (&r, &x, sizeof r);
  return r;
}

/* Check that both the conversion at runtime and the conversion at compile
   time, i.e., constant folding by GCC, yield the expected bit pattern.  The
   latter is forced by the initializer of a constexpr variable which must be a
   constant expression.  */
#define test(fn, lit, expected) \
  { \
    constexpr _Float16 folded = (_Float16) (lit); \
    volatile typeof (lit) v = lit; \
    assert (bits (folded) == expected); \
    assert (bits (truncate##fn##hf (v)) == expected); \
  }

int
main (void)
{
  /* _Decimal32 near the midpoint of two _Float16 values.  */
  test (sd, 3454089E-11DF, 0x243);
  test (sd, 6482005E-11DF, 0x43f);
  test (sd, 9208918E-12DF, 0x9b);
  test (sd, 9790063E-11DF, 0x66b);
  test (sd, 9843707E-11DF, 0x673);
  test (sd, 235672E-7DF, 0x2609);
  test (sd, 4592538E-11DF, 0x303);
  test (sd, -3454089E-11DF, 0x8243);

  /* _Decimal64 near the midpoint of two _Float16 values.  */
  test (dd, 9834766387939454E-22DD, 0x11);
  test (dd, 8258223533630371E-20DD, 0x569);
  test (dd, 5492568016052246E-20DD, 0x399);
  test (dd, 9387731552124023E-21DD, 0x9d);
  test (dd, 2917647361755371E-20DD, 0x1e9);
  test (dd, 2136826515197754E-20DD, 0x167);
  test (dd, 5662441253662109E-22DD, 0x9);
  test (dd, -9834766387939454E-22DD, 0x8011);

  /* Values which are exactly representable or halfway.  */
  test (sd, 0.5DF, 0x3800);
  test (dd, 0.5DD, 0x3800);
  test (sd, 65504.DF, 0x7bff);
  test (dd, 65504.DD, 0x7bff);

  return 0;
}
