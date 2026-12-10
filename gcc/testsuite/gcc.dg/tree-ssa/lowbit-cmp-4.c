/* PR tree-optimization/126626 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */
/* { dg-require-effective-target int32 } */

/* When x & -x has another use it stays live, so only the forms that fold to
   a single comparison or a constant are done.  */

_Bool eq0 (unsigned x, unsigned *out)
{ unsigned y = x & -x; *out = y; return y == 0; }
_Bool eq8 (unsigned x, unsigned *out)
{ unsigned y = x & -x; *out = y; return y == 8; }
_Bool eq6 (unsigned x, unsigned *out)
{ unsigned y = x & -x; *out = y; return y == 6; }
_Bool eqtop (unsigned x, unsigned *out)
{ unsigned y = x & -x; *out = y; return y == 0x80000000u; }

/* { dg-final { scan-tree-dump-not " & 15;" "optimized" } } */
/* { dg-final { scan-tree-dump-times "y_\[0-9\]+ == 8;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) == 0;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) == 2147483648;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "return 0;" 1 "optimized" } } */
