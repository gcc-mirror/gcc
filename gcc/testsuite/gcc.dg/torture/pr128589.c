/* Adding the strlen start length in the narrow signed reduction type must not
   introduce undefined overflow.  */
/* { dg-do run } */
/* { dg-skip-if "short is as wide as int" { short_eq_int } } */

#include <stdlib.h>

__attribute__((noipa)) int
sc_cmp (const char *s)
{
  signed char n = 100;
  for (; *s; s++)
    n++;
  return n < -28;
}

__attribute__((noipa)) int
sh_cmp (const char *s)
{
  short n = 32000;
  for (; *s; s++)
    n++;
  return n < 0;
}

char buf[1200];

int
main (void)
{
  for (int i = 0; i < 50; i++)
    buf[i] = 1;
  if (sc_cmp (buf) != 1)
    abort ();
  for (int i = 50; i < 1000; i++)
    buf[i] = 1;
  if (sh_cmp (buf) != 1)
    abort ();
  return 0;
}
