/* PR target/126250 */
/* { dg-do compile { target { bitint && int128 } } } */
/* { dg-options "-std=c23 -O2" } */

_BitInt(95) g21;
_Bool g29;
int c;

__attribute__((noinline)) void
f4 (void)
{
  g29 = g21;
}

void
f21 (void)
{
  _BitInt(95) x;
  if (c)
    g21 = x;
  f4 ();
  g21 = 301 / g21;
}
