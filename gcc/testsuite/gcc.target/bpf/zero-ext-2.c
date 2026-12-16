/* Without 32-bit ALU instructions, zero extension clears the upper
   half with shifts: an and with 0xffffffff would be with -1.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mcpu=v2" } */

unsigned long long
zext (unsigned int x)
{
  return x;
}

/* { dg-final { scan-assembler-not {&= 0xffffffff} } } */
/* { dg-final { scan-assembler-times {r0 <<= 32} 1 } } */
/* { dg-final { scan-assembler-times {r0 >>= 32} 1 } } */
