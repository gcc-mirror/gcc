/* { dg-do compile } */
/* { dg-options "-O3 -march=armv9-a -mtune=generic-armv9-a -msve-vector-bits=256 -fno-ivopts" } */
/* { dg-require-effective-target aarch64_little_endian } */

/* Reuse a stored vector across a change in element size.  */

#include <arm_sve.h>

typedef svuint8_t v8 __attribute__ ((arm_sve_vector_bits (256)));

static inline void
f (v8 *a)
{
  for (int i = 0; i < 16; i += 8)
    for (int j = 0; j < 4; j++)
      {
	svuint32_t x = svtrn1_u32 (svreinterpret_u32 (a[i + j]),
				 svreinterpret_u32 (a[i + j + 4]));
	svuint32_t y = svtrn2_u32 (svreinterpret_u32 (a[j]),
				 svreinterpret_u32 (a[i + j]));
	a[i + j] = svreinterpret_u8 (x);
	a[i + j + 4] = svreinterpret_u8 (y);
      }
  for (int i = 0; i < 8; i++)
    {
      v8 x = svreinterpret_u8 (svtrn1_u64 (svreinterpret_u64 (a[i]),
					 svreinterpret_u64 (a[i + 8])));
      a[i + 8] = svreinterpret_u8 (svtrn2_u64 (svreinterpret_u64 (a[i]),
					     svreinterpret_u64 (a[i + 8])));
      a[i] = x;
    }
}

void
g (uint8_t *a, long b, uint32_t *c, uint64_t *d, uint8_t *e)
{
  unsigned h = c[10];
  svbool_t p = svptrue_pat_b8 (SV_VL32);
  svbool_t q = svptrue_pat_b8 (SV_VL16);
  svbool_t r = svptrue_pat_b32 (SV_VL8);
  v8 t = svld1_u8 (p, e);
#define T(x) svtbl_u8 (svuzp1_u8 (svuzp1_u8 (svreinterpret_u8 (x), \
		       svdup_u8 (0)), svdup_u8 (0)), t)
  uint32_t k = d[1];
  for (int i = 0; i < 32; i += 8)
    {
      v8 v0 = svreinterpret_u8 (svinsr_n_u64 (svdup_u64 (0), 0));
      svuint32_t v1 = svunpklo_u32 (svunpklo_u16 (v0));
      svuint32_t v2 = svadd_n_u32_x (r, svindex_u32 (0, 1), i);
      svuint32_t v3 = svlsl_u32_x (r, svdup_u32 (1), v2);
      svbool_t p0 = svand_z (
	  r, svcmpne_n_u32 (r, svand_u32_x (r, svdup_u32 (h), v3), 0),
	  svcmpne_n_u32 (r, v1, 0));
      svuint32_t v4 = svsel_u32 (p0, svdup_u32 (1), svdup_u32 (0));
      svbool_t p1 = svcmpne_n_u8 (p, T (v4), 0);
      if (svptest_any (p, p1))
	continue;
      uint8_t *s = a + b, *u = s + 7;
      v8 v[16];
      for (int j = 0; j < 16; j++)
	{
	  v[j] = svsplice_u8 (q, svld1_u8 (q, s), svld1_u8 (q, u));
	  u += b;
	}
      f (v);
      svuint32_t v5 = svmax_n_u32_x (r, svdup_u32 (k), 1);
      svuint32_t v6 = svlsr_n_u32_x (r, v1, 4);
      svbool_t p2 = svcmpne_n_u32 (
	  r, svand_u32_x (r, svdup_u32 (c[1]), v3), 0);
      svuint32_t v7 = svsel_u32 (p2, svdup_u32 (8), svdup_u32 (4));
      v8 v15 = T (v5), v9 = T (v6), v10 = T (v7);
      svbool_t p3 = svcmple_u8 (p, v[7], v15);
      v8 v11 = svabd_u8_x (p, v[6], v[7]);
      v11 = svqadd_u8 (v11, svlsr_n_u8_x (
	  p, svabd_u8_x (p, v[9], v[8]), 1));
      svbool_t p4 = svcmple_u8 (p, v11, v15);
      svbool_t p5 = svand_z (p, svand_z (p, p3, p4), p1);
      if (svptest_any (p, p5))
	continue;
      svbool_t p6 = svcmpgt_u8 (p, v[7], v9);
      svbool_t p7 = svcmpge_n_u8 (p, v10, 6);
      v8 v12 = svdup_u8 (128);
      svint8_t v13 = svqsub_s8_m (p6, svreinterpret_s8 (v12), svdup_s8 (0));
      v8 v14 = sveor_u8_x (p, svreinterpret_u8 (v13), v12);
      v[8] = svsel_u8 (p7, v14, v[8]);
      for (int j = 0; j < 16; j++)
	{
	  svst1_u8 (q, s, v[j]);
	  s += b;
	}
    }
}

/* { dg-final { scan-assembler-not {\tstr\tz[0-9]+, (\[sp, #[0-9]+, mul vl\])\n\tldr\tz[0-9]+, \1} } } */
/* { dg-final { scan-assembler {\tstr\tz[0-9]+, \[sp, #[0-9]+, mul vl\]} } } */
