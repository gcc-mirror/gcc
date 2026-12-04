/* { dg-do compile } */
/* { dg-options "-O2 -march=loongarch64" } */
/* { dg-final { scan-assembler-times "alsl.wu" 1 } } */
/* { dg-final { scan-assembler-times "ld.hu" 1 } } */
/* { dg-final { scan-assembler-times "ld.bu" 1 } } */
/* { dg-final { scan-assembler-not "bstrpick.d" } } */

unsigned long
f1 (unsigned int a)
{
  return a * 4;
}

extern unsigned short b;

unsigned long
f2 ()
{
  return b * 4;
}

extern unsigned char c;

unsigned long
f3 ()
{
  return c * 4;
}
