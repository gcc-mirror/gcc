/* PR middle-end/129213 */
/* { dg-do compile { target bitint } } */
/* { dg-options "-O2" } */

#if __BITINT_MAXWIDTH__ >= 129
unsigned _BitInt(129) a, b;

void
foo ()
{
  a += __builtin_bitexpandg (a, a);
  a += a * b;
}
#endif

#if __BITINT_MAXWIDTH__ >= 1024
unsigned _BitInt(1024) c, d;

void
bar ()
{
  c += __builtin_bitexpandg (c, c);
  c += c * d;
}
#endif
