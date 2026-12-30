/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-modref -fdump-tree-optimized" } */

/* Verify that pointer_adjust_store_p rejects zero bases passed to
   offset-adjusting builtins and maybe_null returns that subsequently undergo
   POINTER_PLUS_EXPR, while still accepting unadjusted maybe_null returns.  */

__attribute__ ((noinline, optimize ("-fno-delete-null-pointer-checks")))
void
bad_mempcpy (const char **pp, const char *src, __SIZE_TYPE__ n)
{
  *pp = (const char *) __builtin_mempcpy ((char *) 0, src, n);
}

__attribute__ ((noinline, optimize ("-fno-delete-null-pointer-checks")))
void
bad_stpcpy (const char **pp, const char *src)
{
  *pp = __builtin_stpcpy ((char *) 0, src);
}

__attribute__ ((noinline))
void
bad_strchr_plus (const char **pp)
{
  *pp = __builtin_strchr (*pp, ' ') + 1;
}

__attribute__ ((noinline))
void
bad_phi_plus (const char **pp, int c)
{
  const char *q = c ? *pp : (const char *) 0;
  *pp = q + 1;
}

__attribute__ ((noinline))
void
good_strchr (const char **pp)
{
  *pp = __builtin_strchr (*pp, ' ');
}

extern void side_effect (void);

static void
helper (const char *s)
{
  if (*s == '[')
    side_effect ();
}

void
caller_mempcpy (const char *src, __SIZE_TYPE__ n)
{
  const char *p = "alpha";
  bad_mempcpy (&p, src, n);
  helper (p);
}

/* { dg-final { scan-ipa-dump "modref analyzing 'good_strchr/\[^\n\]*\n(?:\[^\n\]+\n)*?  parm 0 flags: no_direct_escape pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "modref analyzing 'bad_mempcpy/\[^\n\]*\n(?:\[^\n\]+\n)*?  parm 0 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "modref analyzing 'bad_stpcpy/\[^\n\]*\n(?:\[^\n\]+\n)*?  parm 0 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "modref analyzing 'bad_strchr_plus/\[^\n\]*\n(?:\[^\n\]+\n)*?  parm 0 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump-not "modref analyzing 'bad_phi_plus/\[^\n\]*\n(?:\[^\n\]+\n)*?  parm 0 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-tree-dump "side_effect \\(\\)" "optimized" } } */
