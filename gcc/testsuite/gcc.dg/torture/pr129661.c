/* PR tree-optimization/129661 */
/* { dg-do run } */

char buf[16] = "0123456789";
char *bp;

/* get must be found pure by ipa-pure-const: no noipa.  */
__attribute__((alloc_size (1), noinline)) static char *
get (unsigned long n)
{
  return n <= sizeof buf ? bp : 0;
}

__attribute__((noipa)) unsigned long
f (char *q)
{
  char *p = get (16);
  unsigned long n = __builtin_strlen (p);
  *q = 0;
  return n * 1000 + __builtin_strlen (p);
}

int
main (void)
{
  bp = buf;
  if (f (buf + 2) != 10 * 1000 + 2)
    __builtin_abort ();
  return 0;
}
