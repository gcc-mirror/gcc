/* { dg-do compile } */
/* { dg-require-effective-target power10_ok } */
/* { dg-options "-mdejagnu-cpu=power10 -O2 -fPIC -fno-plt" } */

/* This failed on power10 if -fno-plt is used.  */

void (*foo) (void);
extern void bar (void);

void
baz (void)
{
  bar ();
  if (foo)
    foo ();
}
