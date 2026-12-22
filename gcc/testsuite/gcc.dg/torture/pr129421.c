/* PR tree-optimization/129421 */
/* { dg-do run } */

volatile int n = 1;

int
main ()
{
  char *p = __builtin_calloc (8, 1);
  p[__builtin_strlen (p)] = 8;
  __builtin_memset (p, 0, n);
  if (p[0])
    __builtin_abort ();
  __builtin_free (p);
  return 0;
}
