/* PR tree-optimization/126626 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */
/* { dg-require-effective-target int32 } */

/* Comparisons of the lowest set bit (x & -x) against a constant.  */

/* (x & -x) == 0  ->  x == 0  */
_Bool eq0 (unsigned x) { return (x & -x) == 0; }
_Bool ne0 (unsigned x) { return (x & -x) != 0; }
_Bool seq0 (int x) { return (x & -x) == 0; }
_Bool sne0 (int x) { return (x & -x) != 0; }

/* Power of two constants.  */
_Bool eq8 (unsigned x) { return (x & -x) == 8; }
_Bool ne8 (unsigned x) { return (x & -x) != 8; }
_Bool seq8 (int x) { return (x & -x) == 8; }
_Bool sne8 (int x) { return (x & -x) != 8; }

/* Constant 1 << (precision - 1) degenerates to x == C.  */
_Bool eqtop (unsigned x) { return (x & -x) == 0x80000000u; }
_Bool netop (unsigned x) { return (x & -x) != 0x80000000u; }

/* Non power of two constants.  */
_Bool eq6 (unsigned x) { return (x & -x) == 6; }
_Bool ne6 (unsigned x) { return (x & -x) != 6; }
_Bool seqm3 (int x) { return (x & -x) == -3; }
_Bool snem3 (int x) { return (x & -x) != -3; }

/* The constant 1 only needs the low bit: (bool) x and (bool) ~x.  */
_Bool eq1 (unsigned x) { return (x & -x) == 1; }
_Bool ne1 (unsigned x) { return (x & -x) != 1; }

/* { dg-final { scan-tree-dump-not " = -x_\[0-9\]+" "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) == 0;" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) != 0;" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times " & 15;" 4 "optimized" } } */
/* { dg-final { scan-tree-dump-times "\\(bool\\)" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) == 2147483648;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "x_\[0-9\]+\\(D\\) != 2147483648;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "return 0;" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "return 1;" 2 "optimized" } } */
