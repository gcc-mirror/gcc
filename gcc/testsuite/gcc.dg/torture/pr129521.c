/* PR tree-optimization/129521 */
/* { dg-do run } */

volatile int n = 1;

__attribute__((noipa)) int
f (void)
{
  char *p = __builtin_calloc (8, 1);
  __builtin_strcat (p, "ab");
  __builtin_memset (p, 0, n);
  int r = p[0];
  __builtin_free (p);
  return r;
}

int
main ()
{
  if (f ())
    __builtin_abort ();
  return 0;
}
