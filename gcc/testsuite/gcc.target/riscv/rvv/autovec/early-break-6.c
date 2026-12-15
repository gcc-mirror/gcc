/* { dg-do run } */
/* { dg-require-effective-target riscv_v_ok } */
/* { dg-additional-options "-O3 -march=rv64gcv -mabi=lp64d -std=gnu99 -fno-vect-cost-model -fdump-tree-vect-details" } */

#define N 256

int buf[N + 64] __attribute__ ((aligned (64)));

__attribute__ ((noipa)) int
f (int *a, int n)
{
  int i;
  for (i = 0; i < n; i++)
    if (a[i] == 7)
      break;
  return i;
}

int
main ()
{
  for (int off = 0; off < 32; off++)
    for (int n = 0; n < 128; n++)
      {
       int *a = buf + off;
       if (f (a, n) != n)
         __builtin_abort ();
       for (int pos = 0; pos < n; pos++)
         {
           a[pos] = 7;
           int r = f (a, n);
           a[pos] = 0;
           if (r != pos)
             __builtin_abort ();
         }
      }
  return 0;
}
