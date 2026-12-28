/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-partial-inlining -fdelete-null-pointer-checks -fdump-ipa-fnsummary -fdump-ipa-cp -fdump-ipa-inline-details -fdump-ipa-modref" } */
/* { dg-skip-if "" keeps_null_pointer_checks } */

extern void unknown_fn (const char *, int);
extern volatile int g;

__attribute__ ((noinline)) int
helper (const char *p)
{
  if (*p == '%')
    {
      unknown_fn (p, 1);
      unknown_fn (p, 2);
      unknown_fn (p, 3);
      return 1;
    }
  return 0;
}

__attribute__ ((noinline)) void
adjust_strchr (const char **pp)
{
  *pp = __builtin_strchr (*pp, ' ');
}

static int
scan_strchr_loop (const char *pat)
{
  const char *p = pat;
  while (p && *p)
    {
      if (*p == '[')
	{
	  unknown_fn (p, 1);
	  unknown_fn (p, 2);
	  unknown_fn (p, 3);
	  unknown_fn (p, 4);
	  unknown_fn (p, 5);
	  unknown_fn (p, 6);
	  unknown_fn (p, 7);
	  unknown_fn (p, 8);
	  g = 1;
	}
      p = __builtin_strchr (p, ' ');
      if (!p)
	break;
      ++p;
    }
  return 0;
}

int
pass_strchr_to_helper (const char *pat)
{
  return helper (__builtin_strchr (pat, ' '));
}

static int
scan_memchr_strrchr (const char *pat, __SIZE_TYPE__ n)
{
  const char *p = (const char *) __builtin_memchr (pat, '|', n);
  if (!p)
    p = __builtin_strrchr (pat, ':');
  if (p && *p == '[')
    {
      unknown_fn (p, 1);
      unknown_fn (p, 2);
      unknown_fn (p, 3);
      unknown_fn (p, 4);
      unknown_fn (p, 5);
      unknown_fn (p, 6);
      unknown_fn (p, 7);
      unknown_fn (p, 8);
      g = 3;
      return 1;
    }
  return 0;
}

static int
scan_strstr_strpbrk (const char *pat, const char *needle)
{
  const char *p = __builtin_strstr (pat, needle);
  if (!p)
    p = __builtin_strpbrk (pat, ",;");
  if (p && *p == '[')
    {
      unknown_fn (p, 1);
      unknown_fn (p, 2);
      unknown_fn (p, 3);
      unknown_fn (p, 4);
      unknown_fn (p, 5);
      unknown_fn (p, 6);
      unknown_fn (p, 7);
      unknown_fn (p, 8);
      g = 4;
      return 1;
    }
  return 0;
}

int
caller_clean (const char *needle)
{
  return scan_strchr_loop ("alpha beta gamma")
	 + scan_memchr_strrchr ("a:b,c", 5)
	 + scan_strstr_strpbrk ("a:b,c", needle);
}

int
caller_with_bracket (const char *needle)
{
  return scan_strchr_loop ("alpha [beta] gamma")
	 + scan_memchr_strrchr ("a|b[c]:d", 8)
	 + scan_strstr_strpbrk ("a[b],c", needle);
}

int
caller_unknown1 (const char *s, __SIZE_TYPE__ n, const char *needle)
{
  return scan_strchr_loop (s)
	 + scan_memchr_strrchr (s, n)
	 + scan_strstr_strpbrk (s, needle);
}

int
caller_unknown2 (const char *s, __SIZE_TYPE__ n, const char *needle)
{
  return scan_strchr_loop (s)
	 + scan_memchr_strrchr (s, n)
	 + scan_strstr_strpbrk (s, needle);
}

/* { dg-final { scan-ipa-dump "op0\\\[ref\[^\n\]*unknown_offset\\\]" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op pointer_plus_expr unknown_offset" "cp" } } */
/* { dg-final { scan-ipa-dump "Propagated modref for adjust_strchr/\[^\n\]*\n(?:\[^\n\]+\n)+\[ \]*parm 0 flags: no_direct_escape pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump "Inlined scan_strchr_loop\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined scan_memchr_strrchr\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined scan_strstr_strpbrk\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_strchr_loop\[^\n\]*into caller_with_bracket" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_memchr_strrchr\[^\n\]*into caller_with_bracket" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_strstr_strpbrk\[^\n\]*into caller_with_bracket" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_strchr_loop\[^\n\]*into caller_unknown" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_memchr_strrchr\[^\n\]*into caller_unknown" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_strstr_strpbrk\[^\n\]*into caller_unknown" "inline" } } */
