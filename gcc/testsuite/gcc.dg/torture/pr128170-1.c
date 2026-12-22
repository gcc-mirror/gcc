/* PR tree-optimization/128170 */
/* { dg-do run } */
/* { dg-require-effective-target stpcpy } */

char *strcat (char *, const char *);
char *stpcpy (char *, const char *);

__attribute__((noipa)) unsigned long
f1 (char *b, char *q)
{
  b[0] = 'x'; b[1] = 'y';
  unsigned long n = __builtin_strlen (b + 2);
  *q = 0;
  return n * 1000 + __builtin_strlen (b);
}

__attribute__((noipa)) unsigned long
f2 (char *b, char *q, int c)
{
  b[0] = 'x'; b[1] = 'y';
  unsigned long n = __builtin_strlen (b + 2);
  if (c)
    {
      *q = 0;
      return n * 1000 + __builtin_strlen (b);
    }
  return n;
}

__attribute__((noipa)) unsigned long
f3 (char *b, const char *s, int c)
{
  b[0] = 'x'; b[1] = 'y';
  unsigned long n = __builtin_strlen (b + 2);
  if (c)
    strcat (b, s);
  return n * 1000 + __builtin_strlen (b);
}

int
main (void)
{
  char b1[16] = "0123456789";
  if (f1 (b1, b1 + 2) != 8 * 1000 + 2)
    __builtin_abort ();
  char b2[16] = "0123456789";
  if (f2 (b2, b2 + 2, 1) != 8 * 1000 + 2)
    __builtin_abort ();
  char b3[16] = "01234";
  if (f3 (b3, "ab", 1) != 3 * 1000 + 7)
    __builtin_abort ();
  return 0;
}
