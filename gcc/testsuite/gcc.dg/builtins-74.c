/* PR middle-end/129580 */
/* { dg-do link { target dfp } } */
/* { dg-options "-O2" } */

extern void link_error(void);

int main(void)
{
  /* _Decimal64 */
  if (__builtin_isnormal(1.0dd) == 0)
    link_error ();
  if (__builtin_isnormal(1.00dd) == 0)
    link_error ();
  if (__builtin_isnormal(-1.0dd) == 0)
    link_error ();
  if (__builtin_isnormal(-1.00dd) == 0)
    link_error ();
  if (__builtin_isnormal(0.0dd) != 0)
    link_error ();
  if (__builtin_isnormal(0.00dd) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0dd) != 0)
    link_error ();
  if (__builtin_isnormal(-0.00dd) != 0)
    link_error ();
  if (__builtin_isnormal(0.999999999999999E-383DD) != 0)
    link_error ();

  /* _Decimal32 */
  if (__builtin_isnormal(1.0df) == 0)
    link_error ();
  if (__builtin_isnormal(1.00df) == 0)
    link_error ();
  if (__builtin_isnormal(-1.0df) == 0)
    link_error ();
  if (__builtin_isnormal(-1.00df) == 0)
    link_error ();
  if (__builtin_isnormal(0.0df) != 0)
    link_error ();
  if (__builtin_isnormal(0.00df) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0df) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0df) != 0)
    link_error ();
  if (__builtin_isnormal(0.999999E-95DF) != 0)
    link_error ();

  /* _Decimal128 */
  if (__builtin_isnormal(1.0dl) == 0)
    link_error ();
  if (__builtin_isnormal(1.00dl) == 0)
    link_error ();
  if (__builtin_isnormal(-1.0dl) == 0)
    link_error ();
  if (__builtin_isnormal(-1.00dl) == 0)
    link_error ();
  if (__builtin_isnormal(0.0dl) != 0)
    link_error ();
  if (__builtin_isnormal(0.00dl) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0dl) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0dl) != 0)
    link_error ();
  if (__builtin_isnormal(0.999999999999999999999999999999999E-6143DL) != 0)
    link_error ();

  return 0;
}
