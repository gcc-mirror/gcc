/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */
/* { dg-add-options aarch64_sve } */
/* { dg-additional-options "-fdump-tree-isel" } */

#define N 1024

void __attribute__ ((noipa))
f (int *__restrict a, int *__restrict b, int *__restrict c,
   int *__restrict d)
{
  for (int i = 0; i < N; ++i)
    if (c[i] != 0 && a[i] < b[i])
      d[i] = a[i];
}

/* { dg-final { scan-tree-dump-times "\\.COND_VEC_CMP" 2 "isel" { target aarch64*-*-* } } } */
