/* PR tree-optimization/126627 */
/* { dg-do compile } */
/* { dg-options "-O2 -fsanitize=signed-integer-overflow -fdump-tree-optimized" } */
/* { dg-require-effective-target int32 } */

int f1 (int a) { return (a & (int) -(unsigned) a) < 0; }
int f2 (int a) { return (a & (int) -(unsigned) a) >= 0; }

/* { dg-final { scan-tree-dump-not " & " "optimized" } } */
/* { dg-final { scan-tree-dump-times " == -2147483648" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times " != -2147483648" 1 "optimized" } } */
