/* PR target/126250 */
/* { dg-do compile { target int128 } } */
/* { dg-options "-O2" } */

__int128 g, h;
int c;

void
foo (void)
{
  __int128 x;
  if (c)
    g = x;
  h = g << 33 >> 33;
}
