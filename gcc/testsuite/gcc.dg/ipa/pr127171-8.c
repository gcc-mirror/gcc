/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-partial-inlining -fdelete-null-pointer-checks -fdump-ipa-fnsummary -fdump-ipa-inline-details" } */
/* { dg-skip-if "" keeps_null_pointer_checks } */

extern void unknown_fn (const char *, int);
extern volatile int g;

static int
test_strchr (const char *pat)
{
  const char *p = __builtin_strchr (pat, ' ');
  if (p)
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
      return 1;
    }
  return 0;
}

static int
test_memchr (const char *pat, __SIZE_TYPE__ n)
{
  const char *p = (const char *) __builtin_memchr (pat, ' ', n);
  if (p)
    {
      unknown_fn (p, 1);
      unknown_fn (p, 2);
      unknown_fn (p, 3);
      unknown_fn (p, 4);
      unknown_fn (p, 5);
      unknown_fn (p, 6);
      unknown_fn (p, 7);
      unknown_fn (p, 8);
      g = 2;
      return 1;
    }
  return 0;
}

static int
test_strrchr (const char *pat)
{
  const char *p = __builtin_strrchr (pat, ':');
  if (!p)
    return 0;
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

int
caller_clean (void)
{
  return test_strchr ("singleword")
	 + test_memchr ("singleword", 10)
	 + test_strrchr ("nocolon");
}

int
caller_with_match (void)
{
  return test_strchr ("two words")
	 + test_memchr ("two words", 9)
	 + test_strrchr ("a:b");
}

int
caller_unknown1 (const char *s, __SIZE_TYPE__ n)
{
  return test_strchr (s) + test_memchr (s, n) + test_strrchr (s);
}

int
caller_unknown2 (const char *s, __SIZE_TYPE__ n)
{
  return test_strchr (s) + test_memchr (s, n) + test_strrchr (s);
}

/* { dg-final { scan-ipa-dump "op0\\\[ref\[^\n\]*unknown_offset\\\] == 32" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "op0\\\[ref\[^\n\]*unknown_offset\\\] == 58" "fnsummary" } } */
/* { dg-final { scan-ipa-dump "Inlined test_strchr\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined test_memchr\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined test_strrchr\[^\n\]*into caller_clean" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_strchr\[^\n\]*into caller_with_match" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_memchr\[^\n\]*into caller_with_match" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_strrchr\[^\n\]*into caller_with_match" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_strchr\[^\n\]*into caller_unknown" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_memchr\[^\n\]*into caller_unknown" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined test_strrchr\[^\n\]*into caller_unknown" "inline" } } */
