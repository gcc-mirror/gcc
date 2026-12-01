/* { dg-do run } */
/* { dg-require-effective-target s390_vx } */
/* { dg-options "-O2 -march=z13 -mzvector" } */

#include <vecintrin.h>

__attribute__ ((noipa)) vector unsigned int
pack_di (vector long long a, vector long long b, vector long long *p)
{
  vector unsigned int r = vec_packsu (a, b);
  p[0] = a;
  p[1] = b;
  return r;
}

__attribute__ ((noipa)) vector unsigned short
pack_si (vector int a, vector int b, vector int *p)
{
  vector unsigned short r = vec_packsu (a, b);
  p[0] = a;
  p[1] = b;
  return r;
}

__attribute__ ((noipa)) vector unsigned char
pack_hi (vector short a, vector short b, vector short *p)
{
  vector unsigned char r = vec_packsu (a, b);
  p[0] = a;
  p[1] = b;
  return r;
}

int
main (void)
{
  vector long long da = { -1, 4294967301L };
  vector long long db = { 5, -6 };
  vector long long dkeep[2];
  vector unsigned int dexp = { 0, 4294967295U, 5, 0 };

  if (!vec_all_eq (pack_di (da, db, dkeep), dexp)
      || !vec_all_eq (dkeep[0], da)
      || !vec_all_eq (dkeep[1], db))
    __builtin_abort ();

  vector int sa = { -1, 2, 70000, 4 };
  vector int sb = { 5, -6, 7, 8 };
  vector int skeep[2];
  vector unsigned short sexp = { 0, 2, 65535, 4, 5, 0, 7, 8 };

  if (!vec_all_eq (pack_si (sa, sb, skeep), sexp)
      || !vec_all_eq (skeep[0], sa)
      || !vec_all_eq (skeep[1], sb))
    __builtin_abort ();

  vector short ha = { -1, 2, -3, 4, 300, -6, 7, 8 };
  vector short hb = { 9, -10, 11, 12, 13, 14, -15, 16 };
  vector short hkeep[2];
  vector unsigned char hexp = { 0, 2, 0, 4, 255, 0, 7, 8,
				9, 0, 11, 12, 13, 14, 0, 16 };

  if (!vec_all_eq (pack_hi (ha, hb, hkeep), hexp)
      || !vec_all_eq (hkeep[0], ha)
      || !vec_all_eq (hkeep[1], hb))
    __builtin_abort ();

  return 0;
}
