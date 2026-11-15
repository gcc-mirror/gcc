/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-partial-inlining -fdump-ipa-modref -fdump-ipa-cp -fdump-ipa-inline-details" } */

extern void unknown_fn (const char *, int);
extern volatile int g;

struct Node
{
  const char *value;
  int kind;
};

static int
dispatch_impl (const Node *node, const char *&p)
{
  if (*p == '%')
    {
      p++;
      if (*p == 'n')
	{
	  p++;
	  unknown_fn (node->value, 1);
	  unknown_fn (node->value, 2);
	  unknown_fn (node->value, 3);
	  unknown_fn (node->value, 4);
	  unknown_fn (node->value, 5);
	  unknown_fn (node->value, 6);
	  g = 1;
	  return node->kind == 1 ? 1 : -1;
	}
      unknown_fn (p, 7);
      unknown_fn (p, 8);
      unknown_fn (p, 9);
      unknown_fn (p, 10);
      unknown_fn (p, 11);
      unknown_fn (p, 12);
      return -1;
    }
  if (*p == '!')
    {
      p++;
      unknown_fn (p, 13);
      unknown_fn (p, 14);
      unknown_fn (p, 15);
      unknown_fn (p, 16);
      unknown_fn (p, 17);
      unknown_fn (p, 18);
      return 1;
    }
  if (*p == '\0')
    return 0;
  if (*p == node->value[0])
    {
      p++;
      return 1;
    }
  return -1;
}

static bool
match (const Node *node, const char *pattern)
{
  const char *p = pattern;
  while (*p != '\0')
    {
      while (*p == ' ')
	p++;
      if (*p == '\0')
	break;
      int r = dispatch_impl (node, p);
      if (r < 0)
	return false;
      if (r == 0)
	break;
      while (*p == ' ')
	p++;
      if (*p == '!')
	{
	  unknown_fn (p, 19);
	  unknown_fn (p, 20);
	}
    }
  return true;
}

int
caller_multi (const Node *n, const char *pat)
{
  const char *p = pat;
  return dispatch_impl (n, p);
}

bool
caller_simple (const Node *n)
{
  return match (n, "const");
}

bool
caller_unknown1 (const Node *n, const char *pat)
{
  return match (n, pat) && n->kind == 1;
}

bool
caller_unknown2 (const Node *n, const char *pat)
{
  return match (n, pat) && n->kind == 2;
}

/* { dg-final { scan-ipa-dump "parm 1 flags:\[^\n\]*pointer_adjust" "modref" } } */
/* { dg-final { scan-ipa-dump "op pointer_plus_expr unknown_offset" "cp" } } */
/* { dg-final { scan-ipa-dump-times "Inlined \[^\n\]*dispatch_impl\[^\n\]*into \[^\n\]*match" 1 "inline" } } */
/* { dg-final { scan-ipa-dump "Inlined \[^\n\]*match\[^\n\]*into \[^\n\]*caller_simple" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined \[^\n\]*match\[^\n\]*into \[^\n\]*caller_unknown1" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined \[^\n\]*match\[^\n\]*into \[^\n\]*caller_unknown2" "inline" } } */
