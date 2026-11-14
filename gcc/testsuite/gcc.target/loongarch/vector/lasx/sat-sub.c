/* { dg-do compile } */
/* { dg-options "-O3 -mlasx" } */

#define N 256

void
sat_u_sub_u32 (unsigned int *out, const unsigned int *a, const unsigned int *b)
{
  for (int i = 0; i < N; i++)
    out[i] = (unsigned int)((a[i] - b[i]) & (-(unsigned int)(a[i] >= b[i])));
}

void
sat_u_sub_u64 (unsigned long long *out, const unsigned long long *a,
	       const unsigned long long *b)
{
  for (int i = 0; i < N; i++)
    out[i] = (unsigned long long)((a[i] - b[i])
				  & (-(unsigned long long)(a[i] >= b[i])));
}

void
sat_s_sub_s32 (int *out, const int *a, const int *b)
{
  for (int i = 0; i < N; i++)
    {
      int d;
      out[i] = __builtin_sub_overflow (a[i], b[i], &d)
		   ? (a[i] < 0 ? (int)-2147483647 - 1 : (int)2147483647)
		   : d;
    }
}

void
sat_s_sub_s64 (long long *out, const long long *a, const long long *b)
{
  for (int i = 0; i < N; i++)
    {
      long long d;
      out[i] = __builtin_sub_overflow (a[i], b[i], &d)
		   ? (a[i] < 0 ? (long long)(-9223372036854775807LL - 1)
			       : (long long)9223372036854775807LL)
		   : d;
    }
}

/* { dg-final { scan-assembler "xvssub\\.wu\t" } } */
/* { dg-final { scan-assembler "xvssub\\.du\t" } } */
/* { dg-final { scan-assembler "xvssub\\.w\t" } } */
/* { dg-final { scan-assembler "xvssub\\.d\t" } } */
