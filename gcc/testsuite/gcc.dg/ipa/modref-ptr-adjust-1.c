/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-modref" } */

extern void ext (const char **);

__attribute__ ((noinline)) void
adjust_simple (const char **p, int n)
{
  *p = *p + n;
}

__attribute__ ((noinline)) void
adjust_loop_and_null (const char **p)
{
  const char *s = *p;
  while (*s == ' ')
    s++;
  *p = (*s == '\0') ? 0 : s;
}

__attribute__ ((noinline)) void
adjust_wrapper (const char **p)
{
  adjust_loop_and_null (p);
}

__attribute__ ((noinline)) void
overwrite_other (const char **p, const char *q)
{
  *p = q;
}

__attribute__ ((noinline)) void
overwrite_lit (const char **p)
{
  *p = "abc";
}

__attribute__ ((noinline)) void
escape_ptr (const char **p)
{
  ext (p);
}

/* { dg-final { scan-ipa-dump "Propagated modref for adjust_simple/\[^\n\]*\n(?:\[^\n\]+\n)+\[ \]*parm 0 flags: no_direct_escape pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump "Propagated modref for adjust_loop_and_null/\[^\n\]*\n(?:\[^\n\]+\n)+\[ \]*parm 0 flags: no_direct_escape pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump "Propagated modref for adjust_wrapper/\[^\n\]*\n(?:\[^\n\]+\n)+\[ \]*parm 0 flags: no_direct_escape pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "Propagated modref for overwrite_other/\[^\n\]*\n(?:\[^\n\]+\n)+\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "Propagated modref for overwrite_lit/\[^\n\]*\n(?:\[^\n\]+\n)+\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "Propagated modref for escape_ptr/\[^\n\]*\n(?:\[^\n\]+\n)+\[^\n\]*pointer_adjust" "modref" } } */
