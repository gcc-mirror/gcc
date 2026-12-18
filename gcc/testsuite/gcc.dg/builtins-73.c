/* PR middle-end/129580 */
/* { dg-do link } */
/* { dg-options "-O2 -fno-trapping-math -fno-rounding-math" } */
/* { dg-add-options ieee } */

extern void link_error(void);

int main(void)
{
  if (__builtin_isnormal(__DBL_MIN__/2.0) != 0)
    link_error ();

  if (__builtin_isnormal(__FLT_MIN__/2.0f) != 0)
    link_error ();

  return 0;
}
