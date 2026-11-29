/* PR tree-optimization/126459 */
/* { dg-do compile } */
/* { dg-options "-O2 -ftrapv -fdump-tree-optimized" } */
/* { dg-require-effective-target int32 } */

int f1 (int x) { return x != __INT_MAX__ ? x + 1 : -__INT_MAX__ - 1; }
int f2 (int x) { return x != -__INT_MAX__ - 1 ? x - 1 : __INT_MAX__; }

/* { dg-final { scan-tree-dump-not "PHI" "optimized" } } */
/* { dg-final { scan-tree-dump-not " != " "optimized" } } */
