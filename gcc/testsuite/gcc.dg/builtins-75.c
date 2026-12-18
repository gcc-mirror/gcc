/* PR middle-end/129580 */
/* { dg-do link } */
/* { dg-require-effective-target inff } */
/* { dg-options "-O2 -fno-finite-math-only" } */

extern void link_error(void);

int main(void)
{
  if (__builtin_isnormal(__builtin_inff()) != 0)
    link_error ();
  if (__builtin_isnormal(-__builtin_inff()) != 0)
    link_error ();
  if (__builtin_isnormal(__builtin_nanf("")) != 0)
    link_error ();
  if (__builtin_isnormal(-__builtin_nanf("")) != 0)
    link_error ();
  return 0;
}
