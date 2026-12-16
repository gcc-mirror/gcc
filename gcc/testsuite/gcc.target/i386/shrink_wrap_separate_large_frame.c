/* { dg-do compile { target { { ! ia32 } && { ! { *-*-mingw* *-*-cygwin* } } } } } */
/* { dg-options "-O2 -fdump-rtl-pro_and_epilogue" } */

/* Check that separate shrink wrapping is not disabled for frames
   larger than 32k.  Separate shrink wrapping is not used on SEH
   targets.  */

int foo (int num)
{
  if (!num)
    return 0;

  volatile char buf[40000];
  register int r13 __asm ("r13") = 1;

  buf[0] = 0;

  for ( int i = 0; i < num; i++)
    {
      register int r12 __asm ("r12") = 1;
      asm volatile ("" : "+r" (r12), "+r" (r13));
    }

  return 1;
}
/* { dg-final { scan-rtl-dump "The components we wrap separately are \\\[sep 40 41\\\]" "pro_and_epilogue" } } */
