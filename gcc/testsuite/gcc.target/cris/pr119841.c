/* Check that an eliminable compare used for a branch is eliminated.  */
/* { dg-do compile } */
/* { dg-options "-O2" } */
/* { dg-final { scan-assembler-not "\tcmp|\ttest" } } */

extern void foo(void);

int f(int a, int b, int c)
{
  int d = a - b;

  if (d == 0)
    foo();

  return d + c;
}
