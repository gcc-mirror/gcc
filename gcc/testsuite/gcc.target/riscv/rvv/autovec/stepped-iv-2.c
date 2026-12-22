/* { dg-do run { target riscv_v } } */
/* { dg-additional-options "-std=c99 -O2 -fno-vect-cost-model -mrvv-max-lmul=m8 -mrvv-vector-bits=scalable" } */

/* At VLEN >= 512 a byte index wraps within an m8 group.  The pattern
   number must keep advancing past lane 255.  */

#define N 513

__attribute__ ((noipa)) static void
fill (unsigned char *a, int n)
{
  unsigned char x = 97, y = 100, z = 2, w = 5;
  int i = 0;
  while (n-- > 0)
    {
      a[i++] = x;
      a[i++] = y;
      a[i++] = z;
      a[i++] = w;
      x += 2;
      y += 3;
      z += 5;
      w += 7;
    }
}

int
main (void)
{
  unsigned char a[4 * N];
  fill (a, N);
#pragma GCC novector
  for (int i = 0; i < N; ++i)
    if (a[4 * i] != (unsigned char) (97 + 2 * i)
	|| a[4 * i + 1] != (unsigned char) (100 + 3 * i)
	|| a[4 * i + 2] != (unsigned char) (2 + 5 * i)
	|| a[4 * i + 3] != (unsigned char) (5 + 7 * i))
      __builtin_abort ();
  return 0;
}
