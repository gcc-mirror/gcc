/* { dg-do assemble } */
/* { dg-options "-O2 -save-temps -misa=sm_35" } */

unsigned int rotl_min(unsigned int x, unsigned int y)
{
  unsigned int t = (y < 32) ? y : 32;
  return (x << t) | (x >> (32-t));
}

unsigned int rotr_min(unsigned int x, unsigned int y)
{
  unsigned int t = (y < 32) ? y : 32;
  return (x >> t) | (x << (32-t));
}

/* { dg-final { scan-assembler-times "shf.l.clamp.b32" 1 } } */
/* { dg-final { scan-assembler-times "shf.r.clamp.b32" 1 } } */
/* { dg-final { scan-assembler-not "shf.l.wrap.b32" } } */
/* { dg-final { scan-assembler-not "shf.r.wrap.b32" } } */
/* { dg-final { scan-assembler-not "min.u32" } } */
