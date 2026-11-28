/* { dg-do compile } */
/* { dg-options "-O2 -fnon-call-exceptions -fdump-tree-optimized" } */

/* A possibly zero divisor can trap, so the remainder must be kept.  */

int f1 (int x, int y) { return x % y < y; }
int f2 (int x, int y) { return x % y >= y; }
int f3 (int x, int y) { return y > x % y; }
int f4 (int x, int y) { return y <= x % y; }

/* A known nonzero divisor can still fold.  */
int f5 (int x, int y) { y |= 1; return x % y < y; }

/* { dg-final { scan-tree-dump-times " % " 4 "optimized" } } */
