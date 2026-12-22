/* { dg-do run } */
/* { dg-options "-O0 -msse2 -mno-avx -fno-trapping-math" } */
/* { dg-require-effective-target sse2 } */

#ifndef CHECK_H
#define CHECK_H "sse2-check.h"
#endif

#ifndef TEST
#define TEST sse2_test
#endif

#include CHECK_H

typedef float v4sf __attribute__ ((vector_size (16)));
typedef int v4si __attribute__ ((vector_size (16)));
typedef double v2df __attribute__ ((vector_size (16)));
typedef long long v2di __attribute__ ((vector_size (16)));
#ifdef __x86_64__
typedef float v2sf __attribute__ ((vector_size (8)));
typedef int v2si __attribute__ ((vector_size (8)));
#endif

#define LTGT(a, b) (((a) < (b)) | ((a) > (b)))
#define UNEQ(a, b) (LTGT (a, b) == 0)

__attribute__ ((noipa)) v4si ltgt_v4sf (v4sf a, v4sf b) { return LTGT (a, b); }
__attribute__ ((noipa)) v4si uneq_v4sf (v4sf a, v4sf b) { return UNEQ (a, b); }
__attribute__ ((noipa)) v2di ltgt_v2df (v2df a, v2df b) { return LTGT (a, b); }
__attribute__ ((noipa)) v2di uneq_v2df (v2df a, v2df b) { return UNEQ (a, b); }
#ifdef __x86_64__
__attribute__ ((noipa)) v2si ltgt_v2sf (v2sf a, v2sf b) { return LTGT (a, b); }
__attribute__ ((noipa)) v2si uneq_v2sf (v2sf a, v2sf b) { return UNEQ (a, b); }
#endif

#define CHECK(fn, x, y, e)					\
  do								\
    {								\
      __typeof (e) r1 = fn (x, y), r2 = fn (y, x);		\
      if (__builtin_memcmp (&r1, &e, sizeof (e))		\
	  || __builtin_memcmp (&r2, &e, sizeof (e)))		\
	abort ();						\
    }								\
  while (0)

static void
TEST (void)
{
  v4sf a4 = { 1, 2, 3, __builtin_nanf ("") }, b4 = { 2, 1, 3, 0 };
  v4si lt4 = { -1, -1, 0, 0 }, ue4 = { 0, 0, -1, -1 };
  v2df a2 = { 1, __builtin_nan ("") }, b2 = { 2, 0 };
  v2df c2 = { 2, 3 }, d2 = { 1, 3 };
  v2di lt2 = { -1, 0 }, ue2 = { 0, -1 };
#ifdef __x86_64__
  v2sf a2f = { 1, __builtin_nanf ("") }, b2f = { 2, 0 };
  v2sf c2f = { 2, 3 }, d2f = { 1, 3 };
  v2si lt2f = { -1, 0 }, ue2f = { 0, -1 };
#endif

  CHECK (ltgt_v4sf, a4, b4, lt4);
  CHECK (uneq_v4sf, a4, b4, ue4);
  CHECK (ltgt_v2df, a2, b2, lt2);
  CHECK (uneq_v2df, a2, b2, ue2);
  CHECK (ltgt_v2df, c2, d2, lt2);
  CHECK (uneq_v2df, c2, d2, ue2);
#ifdef __x86_64__
  CHECK (ltgt_v2sf, a2f, b2f, lt2f);
  CHECK (uneq_v2sf, a2f, b2f, ue2f);
  CHECK (ltgt_v2sf, c2f, d2f, lt2f);
  CHECK (uneq_v2sf, c2f, d2f, ue2f);
#endif
}
