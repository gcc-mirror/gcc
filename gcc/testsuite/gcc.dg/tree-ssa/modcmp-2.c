/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

int f1 (int x) { return x % 0 < 0; } /* { dg-warning "division by zero" } */
int f2 (int x) { return 0 <= x % 0; } /* { dg-warning "division by zero" } */

/* { dg-final { scan-tree-dump-times "__builtin_trap" 2 "optimized" } } */
