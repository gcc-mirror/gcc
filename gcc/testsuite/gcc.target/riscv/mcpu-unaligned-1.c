/* { dg-do compile } */
/* { dg-require-effective-target rv64 } */
/* { dg-options "-march=rv64gc -mabi=lp64d -O2 -mcpu=thead-c906 -mtune=rocket" } */

/* -mtune does not stop -mcpu from allowing misaligned scalar accesses.  */

typedef int __attribute__ ((aligned (1))) uint_u;

int
f (uint_u *p)
{
  return *p;
}

/* { dg-final { scan-assembler {\mlw\M} } } */
