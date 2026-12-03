/* Verify that when the result of a folded sprintf call is unused and its
   format string ends with a %s directive without precision, the directive
   is copied with strcpy instead of strlen followed by memcpy.
   { dg-do run }
   { dg-options "-O2 -Wno-format -fdump-tree-optimized" } */

__attribute__ ((noipa)) void
s_only (char *d, const char *s)
{
  __builtin_sprintf (d, "%s", s);
}

__attribute__ ((noipa)) void
foo_s (char *d, const char *s)
{
  __builtin_sprintf (d, "foo%s", s);
}

int
main (void)
{
  char buf[32];

  __builtin_memset (buf, 'x', sizeof buf);
  s_only (buf, "abc");
  if (__builtin_strcmp (buf, "abc") != 0)
    __builtin_abort ();

  __builtin_memset (buf, 'x', sizeof buf);
  s_only (buf, "");
  if (__builtin_strcmp (buf, "") != 0)
    __builtin_abort ();

  __builtin_memset (buf, 'x', sizeof buf);
  foo_s (buf, "abc");
  if (__builtin_strcmp (buf, "fooabc") != 0)
    __builtin_abort ();

  return 0;
}

/* { dg-final { scan-tree-dump-not "sprintf \\(" "optimized" } } */
/* { dg-final { scan-tree-dump-not "strlen \\(" "optimized" } } */
