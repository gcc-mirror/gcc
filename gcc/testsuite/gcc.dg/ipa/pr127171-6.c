/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-partial-inlining -fdump-ipa-modref -fdump-ipa-cp -fdump-ipa-inline-details" } */

extern void unknown_fn (const char *, int);
extern volatile int g;

static __attribute__ ((noinline)) int
step_adjust (const char **pp)
{
  if (**pp == ':')
    {
      ++(*pp);
      return 1;
    }
  if (**pp == '\0')
    return 0;
  ++(*pp);
  return 1;
}

static int
scan_pat (const char *pat)
{
  const char *p = pat;
  while (step_adjust (&p))
    {
      if (*p == 'Z')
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
    }
  return 0;
}

static int
dispatch_step (const char **pp)
{
  if (**pp == '\0')
    return 0;
  if (**pp == 'Z')
    {
      unknown_fn (*pp, 1);
      unknown_fn (*pp, 2);
      unknown_fn (*pp, 3);
      unknown_fn (*pp, 4);
      unknown_fn (*pp, 5);
      unknown_fn (*pp, 6);
      unknown_fn (*pp, 7);
      unknown_fn (*pp, 8);
      g = 1;
      return -1;
    }
  ++(*pp);
  return 1;
}

static int
run_dispatch (const char *pat)
{
  const char *p = pat;
  int r;
  while ((r = dispatch_step (&p)) > 0)
    ;
  return r;
}

int
caller_lit (void)
{
  return scan_pat ("a:b:c") + run_dispatch ("abc");
}

int
caller_unknown1 (const char *s, const char *t)
{
  return scan_pat (s) + run_dispatch (t);
}

int
caller_unknown2 (const char *s, const char *t)
{
  return scan_pat (s) + run_dispatch (t) + dispatch_step (&s);
}

/* { dg-final { scan-ipa-dump "parm 0 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump "op pointer_plus_expr unknown_offset" "cp" } } */
/* { dg-final { scan-ipa-dump "Inlined scan_pat\[^\n\]*into caller_lit" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_pat\[^\n\]*into caller_unknown1" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined scan_pat\[^\n\]*into caller_unknown2" "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined dispatch_step\[^\n\]*into run_dispatch\[^\n\]*\n\[^\n\]*" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined dispatch_step\[^\n\]*into caller_unknown2" "inline" } } */
