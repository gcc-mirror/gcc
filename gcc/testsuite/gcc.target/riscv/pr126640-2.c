/* { dg-do compile } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gc -mabi=lp64d -O2 -mcpu=thead-c906" } */

/* -mcpu allows misaligned scalar accesses, even with -march.  */

typedef int __attribute__ ((aligned (1))) uint_u;

int
f (uint_u *p)
{
  return *p;
}

/* { dg-final { scan-assembler {\mlw\M} } } */
