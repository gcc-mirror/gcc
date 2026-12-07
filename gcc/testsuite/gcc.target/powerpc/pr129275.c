/* PR target/129275 */
/* { dg-do compile { target { powerpc*-*-linux* && lp64 } } } */
/* { dg-options "-mdejagnu-cpu=power10" } */
/* { dg-additional-options "-fPIC" { target fpic } } */

void
foo (void)
{
  __asm__ volatile ("" ::: "r30");
}
