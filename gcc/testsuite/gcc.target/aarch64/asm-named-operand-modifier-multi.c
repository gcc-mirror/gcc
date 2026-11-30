/* { dg-do compile } */
/* { dg-options "-O2" } */

int
f (int input)
{
  int output;
  __asm__ volatile ("mov %[w:0,1], %[w:1]"
		    : "=r" (output)
		    : "r" (input));
  return output;
}

/* { dg-final { scan-assembler {mov[ \t]+w[0-9]+, w[0-9]+} } } */
