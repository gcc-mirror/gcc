/* { dg-do assemble { target { *-*-linux* } } } */
/* { dg-options "-O2 -g" } */
/* PR middle-end/128668 */

void
f (int x)
{
  __asm__ volatile (".set .Lbefore, %=" :);
  int ghost = x + 1;
  /* No executable instruction separates these asms.  Debug notes must
     not advance the number substituted for %= between them.  */
  __asm__ volatile (".if %= != .Lbefore + 1\n\t"
		    ".error \"debug note changed asm number\"\n\t"
		    ".endif" :);
}
