/* { dg-add-options vect_early_break } */
/* { dg-do compile } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_int } */

#define N 1000
short a[N] = {0};
short b[N] = {0};

short foo (void)
{
  for (unsigned short i = 0; i < N; i++)
    {
      if (a[i] > b[i])
	return a[i];
    }
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-tree-dump "early break does not require epilog" "vect" { target { aarch64*-*-* riscv*-*-* } } } } */
/* { dg-final { scan-tree-dump-not "early break does not require epilog" "vect" { target { ! { aarch64*-*-* riscv*-*-* } } } } } */
