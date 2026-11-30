/* { dg-do compile } */
/* { dg-options "-O2" } */

void
named_too_large (void)
{
  __asm__ volatile ("// %[k:0]" : : "i" (16)); /* { dg-error "invalid operand for.*%k" } */
}
