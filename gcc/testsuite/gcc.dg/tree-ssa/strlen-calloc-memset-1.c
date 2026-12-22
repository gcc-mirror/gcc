/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-strlen1" } */

char *stpcpy (char *, const char *);
void use (char *);

void
f (const char *s, int n)
{
  char *p = __builtin_calloc (8, 1);
  __builtin_strcpy (p, s);
  __builtin_memset (p, 0, n);
  use (p);
}

void
g (const char *s)
{
  char *p = __builtin_malloc (8);
  __builtin_strcpy (p, s);
  __builtin_memset (p, 0, 8);
  use (p);
}

/* { dg-final { scan-tree-dump-times "__builtin_calloc" 1 "strlen1" } } */
/* { dg-final { scan-tree-dump-times "__builtin_memset" 2 "strlen1" } } */
