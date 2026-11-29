/* { dg-do compile } */
/* { dg-options "-O2 -ftrapv -fdump-tree-optimized" } */
/* { dg-require-effective-target int32 } */

int f1 (int x) { return ((x + 1) | (1 - x)) < 0; }
int f2 (int x) { return (x | (6 - x)) < 0; }
int f3 (int x) { return ((x + 6) | -x) < 0; }
int f4 (int x) { return (x | -x) < 0; }
int f5 (int x) { return (unsigned) ((x + 1) | (1 - x)) >> 31; }
int f6 (int x) { return (unsigned) (x | -x) >> 31; }

/* { dg-final { scan-tree-dump-times " \\| " 6 "optimized" } } */
