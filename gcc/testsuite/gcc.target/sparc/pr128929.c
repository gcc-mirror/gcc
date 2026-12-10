/* PR debug/128929 */
/* { dg-do compile } */
/* { dg-options "-O2 -g" } */

__attribute__((noipa)) void
foo (int x)
{
  asm volatile ("" : : "r" (x) : "memory");
}

int
main (void)
{
  int i;
  asm volatile ("" : "=r" (i) : "0" (42));
  foo (i);
  foo (i);
  return 0;
}

/* The label for DW_AT_call_return_pc must follow the delay slot, and
   must not be followed by a second label at the same address.  */
/* { dg-final { scan-assembler-times "call\tfoo, 0\n\t \[^\n\]*\n\\.LVL\[0-9\]+:" 2 } } */
/* { dg-final { scan-assembler-not "\\.LVL\[0-9\]+:\n\\.LVL\[0-9\]+:" } } */
