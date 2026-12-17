/* { dg-do compile } */
/* { dg-options "-O3 -mavx512bw -mtune=generic --param=vect-partial-vector-usage=1 -fdump-tree-vect-optimized" } */

/* Verify that mixed-mode vectorized epilogues (LOOP_VINFO_EPILOGUE_P with
   masked partial vectors) are excluded from profitability versioning and
   keep full main loop + masked vectorized epilogue intact.  */

int
epilog_mask (signed char *data, int n)
{
  int sum = 0;
  for (int i = 0; i < n; ++i)
    sum += data[i];
  return sum;
}

/* { dg-final { scan-tree-dump-times "loop vectorized using 64 byte vectors" 1 "vect" } } */
/* { dg-final { scan-tree-dump-times "epilogue loop vectorized using masked 64 byte vectors" 1 "vect" } } */
