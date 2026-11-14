/* { dg-do compile } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gc -mabi=lp64d -O2 -mtune=rocket" } */

typedef int __attribute__ ((aligned (1))) uint_u;

__attribute__ ((target ("cpu=thead-c906;tune=thead-c906"))) int
f (uint_u *p)
{
  return *p;
}

/* { dg-final { scan-assembler {\mlw\M} } } */
/* { dg-final { scan-assembler-not {\mlbu\M} } } */
