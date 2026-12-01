/* { dg-do compile } */
/* { dg-options "-O2 -march=z13" } */
/* { dg-final { scan-assembler-times "\tvperm\t" 1 } } */

/* If the result of __builtin_s390_vperm is not used, this used to ICE.  */

typedef unsigned char v16qi __attribute__ ((vector_size (16)));

void
unused (v16qi a, v16qi b, v16qi c)
{
  __builtin_s390_vperm (a, b, c);
}

v16qi
used (v16qi a, v16qi b, v16qi c)
{
  return __builtin_s390_vperm (a, b, c);
}
