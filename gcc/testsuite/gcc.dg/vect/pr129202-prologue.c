/* PR tree-optimization/129202: dominators after alignment prologue peeling
   of a loop versioned for bitfield lowering.  */
/* { dg-do compile { target x86_64-*-* } } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target bitint } */
/* { dg-additional-options "-O3 -std=gnu23 -fchecking=2 -mtune=atom -mprefer-vector-width=128 -fdump-tree-ifcvt-details -fdump-tree-vect-details" } */

struct s
{
  _BitInt (255) b;
  _BitInt (13) c : 7;
} __attribute__ ((aligned (16)));

void
f (struct s *restrict p, int *restrict q, _BitInt (5) x, long n)
{
  p = __builtin_assume_aligned (p, 16);
  q = __builtin_assume_aligned (q, 16, 4);
  for (long i = 0; i < n; i++)
    {
      p[i].c = p[x * i].b = (_BitInt (255)) x << 76;
      q[i] = 1;
    }
}

/* These exact dump messages depend on the LP64 _BitInt lowering.  */
/* { dg-final { scan-tree-dump "Bitfield OK to lower" "ifcvt" { target lp64 } } } */
/* { dg-final { scan-tree-dump "Peeling for alignment will be applied" "vect" { target lp64 } } } */
/* { dg-final { scan-tree-dump {Try peeling by [1-9]} "vect" } } */
