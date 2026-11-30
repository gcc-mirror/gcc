/* { dg-do compile } */
/* { dg-options "-O2" } */

void
f (int value)
{
  if (0)
    __asm__ ("mov %[unknown_modifier:value], %0" : : [value] "r" (value)); /* { dg-error "invalid operand modifier .unknown_modifier." } */
  if (0)
    __asm__ ("mov %[w_extra:value], %0" : : [value] "r" (value)); /* { dg-error "invalid operand modifier .w_extra." } */
  if (0)
    __asm__ ("mov %[ENDIAN_LANE1:value], %0" : : [value] "r" (value)); /* { dg-error "invalid operand modifier" } */
}
