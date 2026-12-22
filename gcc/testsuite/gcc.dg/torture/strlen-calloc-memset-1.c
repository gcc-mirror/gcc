/* { dg-do run } */
/* { dg-require-effective-target stpcpy } */

char *stpcpy (char *, const char *);

volatile int n = 8;

__attribute__((noipa)) int
chk (char *p)
{
  int r = 0;
  for (int i = 0; i < 8; i++)
    r |= ((volatile char *) p)[i];
  __builtin_free (p);
  return r;
}

__attribute__((noipa)) int
f1 (const char *s)
{
  char *p = __builtin_calloc (8, 1);
  __builtin_strcpy (p, s);
  __builtin_memset (p, 0, n);
  return chk (p);
}

__attribute__((noipa)) int
f2 (const char *s)
{
  char *p = __builtin_calloc (8, 1);
  __builtin_strcat (p, s);
  __builtin_memset (p, 0, n);
  return chk (p);
}

__attribute__((noipa)) int
f3 (const char *s)
{
  char *p = __builtin_calloc (8, 1);
  __builtin_stpcpy (p, s);
  __builtin_memset (p, 0, n);
  return chk (p);
}

__attribute__((noipa)) int
f4 (const char *s)
{
  char *p = __builtin_malloc (8);
  __builtin_strcpy (p, s);
  __builtin_memset (p, 0, 8);
  return chk (p);
}

int
main ()
{
  if (f1 ("ab") || f2 ("ab") || f3 ("ab") || f4 ("ab"))
    __builtin_abort ();
  return 0;
}
