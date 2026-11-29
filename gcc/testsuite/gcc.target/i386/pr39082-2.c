/* PR target/39082 */
/* { dg-do compile { target { *-*-linux* && { ! ia32 } } } } */
/* { dg-options "-O2" } */

/* Both members are long double, so the classes are X86_64_X87_CLASS and
   X86_64_X87UP_CLASS, there is no ABI change and no note.  */

union un
{
  long double x;
  long double y;
};

extern union un bar (union un);

union un foo (union un u) { return bar (u); }

/* { dg-bogus "the ABI of passing" "" { target *-*-* } 0 } */
