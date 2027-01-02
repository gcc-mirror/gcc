/* { dg-options "-O2 -fchecking=1" } */
/* { dg-require-profiling "-fauto-profile" } */

/* Verify that determine_scale handles saturated GUESSED_LOCAL block counts
   (2^60 - 2) from deeply nested loops without uint64_t overflow or
   ICE/SIGFPE.  */

volatile int sink;

__attribute__ ((noinline)) int
deep_nest (int n, volatile int *out)
{
  int s = 0;
  for (int i0 = 0; i0 < n; i0++)
  for (int i1 = 0; i1 < n; i1++)
  for (int i2 = 0; i2 < n; i2++)
  for (int i3 = 0; i3 < n; i3++)
  for (int i4 = 0; i4 < n; i4++)
  for (int i5 = 0; i5 < n; i5++)
  for (int i6 = 0; i6 < n; i6++)
  for (int i7 = 0; i7 < n; i7++)
  for (int i8 = 0; i8 < n; i8++)
  for (int i9 = 0; i9 < n; i9++)
  for (int i10 = 0; i10 < n; i10++)
  for (int i11 = 0; i11 < n; i11++)
  for (int i12 = 0; i12 < n; i12++)
  for (int i13 = 0; i13 < n; i13++)
  for (int i14 = 0; i14 < n; i14++)
  for (int i15 = 0; i15 < n; i15++)
  for (int i16 = 0; i16 < n; i16++)
  for (int i17 = 0; i17 < n; i17++)
  for (int i18 = 0; i18 < n; i18++)
    {
      int v = *out + i0 + i18;
      if (v & 1)
	s += v;
      else
	s -= v;
      if (v & 2)
	s ^= v;
      if (v & 4)
	s += v + 3;
      else
	s += v + 5;
      if (v & 8)
	s ^= v + 7;
      if (v & 16)
	s += v * 2;
      if (v & 32)
	s += v * 3;
      *out = s;
    }
  return s;
}

int
main (void)
{
  int total = 0;
  for (int iter = 0; iter < 5000000; iter++)
    total += deep_nest (1, &sink);
  sink = total;
  return 0;
}
