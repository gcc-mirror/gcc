/* { dg-do compile } */
/* { dg-options "-O2" } */
/* { dg-additional-options "-fno-PIE" { target ia32 } } */
/* { dg-additional-options "-mdynamic-no-pic" { target { *-*-darwin* && ia32 } } } */

extern int a;
extern int b;
extern int c;

int foo(int choose_a)
{
  int *p;
  if (choose_a)
    p = &a;
  else
    p = &b;
  return p != &c;
}

int bar ()
{
  return &a != &c;
}

/* We should not optimize away either comparison.  */
/* Darwin is always PIC for 64-bit, and an extern global is reached through the GOT
   rather than as an immediate, so the compare is duplicated into both arms of the if
   instead of being merged after a phi.  Neither is optimised away, which is what this
   test is about.  ia32 Darwin gets -mdynamic-no-pic above and matches everyone else.  */
/* { dg-final { scan-assembler-times "cmp" 2 { target { { ! *-*-darwin* } || ia32 } } } } */
/* { dg-final { scan-assembler-times "cmp" 3 { target { *-*-darwin* && lp64 } } } } */
