/* A floating point select kept as UNSPEC_SSE_MOVCC must be costed as the
   and, andnot and or it is split into, so that the parallel cost model of
   if-conversion still accepts a block that also has integer selects and
   moves on the same condition.  Clearwater Forest doesn't use blendv for
   conditional moves.  Reduced from 731.astcenc_r.  */
/* { dg-do compile } */
/* { dg-options "-O3 -fno-tree-vectorize -fno-trapping-math -march=clearwaterforest -mfpmath=sse -fdump-rtl-ce1-details" } */

typedef struct { float m[3]; } vfloat3;
typedef struct { int m[3]; } vint3;

static inline vfloat3
select_f (vfloat3 a, vfloat3 b, vint3 c)
{
  vfloat3 r;
  for (int i = 0; i < 3; i++)
    r.m[i] = (c.m[i] & (int) 0x80000000) ? b.m[i] : a.m[i];
  return r;
}

static inline vint3
select_i (vint3 a, vint3 b, vint3 c)
{
  vint3 r;
  for (int i = 0; i < 3; i++)
    r.m[i] = (c.m[i] & (int) 0x80000000) ? b.m[i] : a.m[i];
  return r;
}

void
foo (const float *restrict in, float *restrict wout,
     unsigned char *restrict qout, float scale, float slow, float qm1,
     float rscale, float low, int n)
{
  for (int i = 0; i < n; i += 3)
    {
      vfloat3 ix, ixl, ixh;
      vint3 li, hi, mask;
      for (int j = 0; j < 3; j++)
	{
	  float v = in[i + j] * scale - slow;
	  int wl = (int) (v * qm1);
	  ix.m[j] = v;
	  li.m[j] = wl * 3;
	  hi.m[j] = (wl + 1) * 3;
	  ixl.m[j] = (float) li.m[j];
	  ixh.m[j] = (float) hi.m[j];
	  mask.m[j] = (ixl.m[j] + ixh.m[j] < 128.0f * ix.m[j]) ? -1 : 0;
	}
      vint3 w = select_i (li, hi, mask);
      ixl = select_f (ixl, ixh, mask);
      for (int j = 0; j < 3; j++)
	{
	  wout[i + j] = ixl.m[j] * rscale + low;
	  qout[i + j] = (unsigned char) w.m[j];
	}
    }
}

/* { dg-final { scan-rtl-dump-times "Conversion succeeded" 5 "ce1" } } */
