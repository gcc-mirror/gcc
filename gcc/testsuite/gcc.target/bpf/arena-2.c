/* Check the direction of explicit conversions between the arena and the
   generic address spaces.  */

/* { dg-do compile } */
/* { dg-require-effective-target bpf_arena } */
/* { dg-options "-O2 -masm=pseudoc" } */

int __arena *
to_arena (int *p)
{
  return (int __arena *) p;
}

int *
from_arena (int __arena *p)
{
  return (int *) p;
}

/* { dg-final { scan-assembler "addr_space_cast\\(r\[0-9\]+, 1, 0\\)" } } */
/* { dg-final { scan-assembler "addr_space_cast\\(r\[0-9\]+, 0, 1\\)" } } */
