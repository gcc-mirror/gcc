/* { dg-do compile } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" "-flto" } } */
/* { dg-options "-march=rv64gc_zibi -mabi=lp64d -mtune=sifive-7-series" } */

/* The SFB conditional move takes no Zibi immediate.  */
long
f (long x, long a, long b)
{
  return x == 5 ? a : b;
}

/* { dg-final { scan-assembler "\tbne\t\[^\n\]+,1f\t# movcc" } } */
