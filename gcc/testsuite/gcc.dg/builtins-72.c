/* PR middle-end/129580 */
/* { dg-do link } */
/* { dg-require-effective-target inf } */
/* { dg-options "-O2 -fno-finite-math-only" } */

extern void link_error(void);

int main(void)
{
  if (__builtin_isnormal(__builtin_inf()) != 0)
    link_error ();
  if (__builtin_isnormal(-__builtin_inf()) != 0)
    link_error ();
  if (__builtin_isnormal(__builtin_nan("")) != 0)
    link_error ();
  if (__builtin_isnormal(-__builtin_nan("")) != 0)
    link_error ();
  return 0;
}
