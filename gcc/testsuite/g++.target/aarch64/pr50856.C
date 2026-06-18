/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

/* vector a CMP b ? a - b : b - a -> abs(a - b).  Folds when the
   target has a vector abs.  */

typedef short v8hi __attribute__ ((vector_size (16)));
typedef int v4si __attribute__ ((vector_size (16)));

v8hi abd_h (v8hi a, v8hi b)
{
  return a > b ? a - b : b - a;
}

v4si abd_s (v4si a, v4si b)
{
  return a >= b ? a - b : b - a;
}

/* Same-width -abs must not fold.  */
v8hi nabd_h (v8hi a, v8hi b)
{
  return a < b ? a - b : b - a;
}

/* { dg-final { scan-tree-dump-times "ABS_EXPR" 2 "optimized" } } */
