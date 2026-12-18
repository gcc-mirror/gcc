/* PR middle-end/129580 */
/* { dg-do link } */
/* { dg-options "-O2" } */

extern void link_error(void);

int main(void)
{
  if (__builtin_isnormal(1.0) == 0)
    link_error ();
  if (__builtin_isnormal(-1.0) == 0)
    link_error ();
  if (__builtin_isnormal(0.0) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0) != 0)
    link_error ();

  if (__builtin_isnormal(1.0f) == 0)
    link_error ();
  if (__builtin_isnormal(-1.0f) == 0)
    link_error ();
  if (__builtin_isnormal(0.0f) != 0)
    link_error ();
  if (__builtin_isnormal(-0.0f) != 0)
    link_error ();

  return 0;
}
