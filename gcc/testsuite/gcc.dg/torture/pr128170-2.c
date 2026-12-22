/* PR tree-optimization/128170 */
/* { dg-do compile } */

/* The ICE needs stpcpy to be undeclared: no <string.h>.  */
char *strcat (char *, const char *);

unsigned long
f (char *b, const char *s)
{
  b[0] = 'x'; b[1] = 'y';
  unsigned long n = __builtin_strlen (b + 2);
  strcat (b, s);
  return n * 1000 + __builtin_strlen (b);
}
