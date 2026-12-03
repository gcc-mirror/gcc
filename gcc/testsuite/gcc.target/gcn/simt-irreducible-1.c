/* Ensure that SIMT conditionals work with irreducible loops (loops with
   more than one entry block), with lanes diverging on the entry taken and
   on the number of iterations.  */

/* { dg-do run } */
/* { dg-require-effective-target amdgcn_simt } */
/* { dg-additional-options "-O2 -fdump-rtl-simt_cbranch" } */

#ifndef __SIMT__
#error "This test requires -msimt"
#endif

#define TID __builtin_gcn_dim_pos (2)

/* Global variables aren't thread-local.  */
int res[64];
int a[16] = { 3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3 };

/* The loop can be entered at the top or in the middle.  */

int __attribute__((noinline))
f (int n, int start)
{
  int i = 0, s = 0;
  if (start)
    goto mid;
  for (;;)
    {
      s += a[i];
    mid:
      s += 2 * i + 1;
      if (++i >= n)
	break;
    }
  return s;
}

/* Note: main enters in single-threaded mode.  */
int
main ()
{
  int i, j, A;

  A = __builtin_gcn_simt_enter (1, 2);

  res[TID] = f (TID % 13 + 1, TID & 1);

  __builtin_gcn_simt_exit (A);

  /* Use single-threading to check the results because broken multithread
     might also have broken checking.  */
  for (i = 0; i < 64; i++)
    {
      int n = i % 13 + 1, expect = 0;
      for (j = 0; j < n; j++)
	expect += 2 * j + 1 + (j == 0 && (i & 1) ? 0 : a[j]);
      if (res[i] != expect)
	__builtin_exit (1);
    }
  return 0;
}

/* { dg-final { scan-rtl-dump "Irreducible loop with header" "simt_cbranch" } } */
