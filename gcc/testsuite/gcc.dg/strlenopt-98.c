/* PR tree-optimization/128196 - wrong strlen result after strnlen
   of a string with a known prefix.
   { dg-do run }
   { dg-options "-O2 -Wall" } */

#include "strlenopt.h"

#define NOIPA __attribute__ ((noipa))

#if defined(__hpux__)
extern void *memchr (const void *, int, size_t);
NOIPA size_t
strnlen (const char *s, size_t n)
{
  const char *p = (const char *) memchr (s, '\0', n);
  return p ? (size_t) (p - s) : n;
}
#endif

NOIPA size_t
f (const char *s)
{
  char b[16];
  strcpy (b, s);
  memcpy (b, "abc", 3);
  size_t n = strnlen (b, 5);
  return n * 100 + strlen (b);
}

NOIPA unsigned long
g (void)
{
  char b[16];
  __builtin_memcpy (b, "0123456789", 11);
  __builtin_memcpy (b, "abc", 3);
  unsigned long n = __builtin_strnlen (b, 5);
  return n * 100 + __builtin_strlen (b);
}

int
main (void)
{
  if (f ("0123456789") != 510)
    abort ();
  if (g () != 510)
    abort ();
  return 0;
}
