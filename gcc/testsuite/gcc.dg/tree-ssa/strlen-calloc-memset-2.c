/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-strlen1" } */

void use (char *);

/* The first memset writes only zeros, so the second is redundant.  */

void
f (int n, int m)
{
  char *p = __builtin_calloc (16, 1);
  __builtin_memset (p + 4, 0, m);
  __builtin_memset (p, 0, n);
  use (p);
}

void
g (int n, int m)
{
  char *p = __builtin_calloc (16, 1);
  __builtin_memset (p + 4, 1, m);
  __builtin_memset (p, 0, n);
  use (p);
}

/* { dg-final { scan-tree-dump-times "__builtin_memset" 3 "strlen1" } } */
