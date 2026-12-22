/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv -mabi=lp64d --param=riscv-autovec-mode=V4QI -fdump-tree-vect-details" } */

/* A variable trip count normally uses a scalable mode.  Check that the
   autovec-mode parameter selects V4QI and creates an epilogue.  */

void
foo (int *a, int *b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = b[i] + 1;
}

/* { dg-final { scan-tree-dump "Choosing vector mode V4QI" "vect" } } */
/* { dg-final { scan-tree-dump "operating on partial vectors." "vect" } } */
