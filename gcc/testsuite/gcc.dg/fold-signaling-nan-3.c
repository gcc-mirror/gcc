/* { dg-do compile } */
/* { dg-options "-O2 -fsignaling-nans -fdump-tree-optimized" } */
/* { dg-add-options ieee } */

#define S __builtin_nans ("")
#define Q __builtin_nan ("")

double f1 (int *e) { return __builtin_frexp (S, e); }
float f2 (int *e) { return __builtin_frexpf (__builtin_nansf (""), e); }
double f3 (int *e) { return __builtin_frexp (Q, e); }
double f4 (double *i) { return __builtin_modf (S, i); }
long double f5 (long double *i) { return __builtin_modfl (__builtin_nansl (""), i); }
double f6 (double *i) { return __builtin_modf (Q, i); }
double f7 (void) { return __builtin_logb (S); }
double f8 (void) { return __builtin_logb (Q); }
double f9 (void) { return __builtin_significand (S); }
double f10 (int n) { return __builtin_ldexp (S, n); }
double f11 (int n) { return __builtin_ldexp (Q, n); }
double f12 (double x) { return __builtin_scalbn (x, 0); }
double f13 (double x) { return __builtin_hypot (x, 0.0); }
double f14 (double x) { return __builtin_cabs (__builtin_complex (0.0, x)); }
double f15 (double x) { return __builtin_pow (1.0, x); }
double f16 (double x) { return __builtin_pow (x, 0.0); }
double f17 (double x) { return __builtin_pow (x, 1.0); }

/* { dg-final { scan-tree-dump-times "__builtin_frexp \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_frexpf \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_modf \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_modfl \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_logb \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_significand \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_ldexp \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_scalbn \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_hypot \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_cabs \\\(" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "__builtin_pow \\\(" 3 "optimized" } } */
