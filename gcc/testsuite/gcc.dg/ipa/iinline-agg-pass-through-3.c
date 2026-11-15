/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-semantic-interposition -fno-speculatively-call-stored-functions -fdump-ipa-cp -fdump-ipa-inline" } */

/* Verify that indirect inlining consults caller aggregate values passed
   by value via IPA_JF_PASS_THROUGH.  */

struct S
{
  int (*fn) (int);
  long pad[4];
};

static int
f1 (int x)
{
  return x + 13;
}

int
call_val (struct S s, int x)
{
  return s.fn (x);
}

static __attribute__ ((noinline)) int
outer_val (struct S s, int x)
{
  return call_val (s, x);
}

int
entry_val (int x)
{
  struct S s = { f1, { 1, 2, 3, 4 } };
  return outer_val (s, x);
}

/* { dg-final { scan-ipa-dump "Discovered an indirect call to a known target \\(call_val/\[^\n\]*-> f1/" "inline" } } */
/* { dg-final { scan-ipa-dump "Function f1/\[^\n\]* is inline copy in outer_val.constprop" "inline" } } */
