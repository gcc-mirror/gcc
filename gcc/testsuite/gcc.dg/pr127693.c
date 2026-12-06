/* PR tree-optimization/127693 */
/* { dg-do compile } */
/* { dg-options "-O2 -std=c23" } */

int g (const char *) __attribute__((pure));

int
f (void)
{
  const char *p = "abc";
  [[gnu::assume (g (p) == 3)]];
  return g (p);
}
