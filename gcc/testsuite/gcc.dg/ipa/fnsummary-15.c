/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-ipa-cp-clone -fdump-ipa-inline-details" } */

/* Verify that nonspecialized_time retains calls in the non-constant arm of
   __builtin_constant_p (x).  */

extern int slow_call (int);

static int
helper (int x)
{
  if (__builtin_constant_p (x))
    return x + 1;
  else
    return slow_call (x);
}

int
call_const (void)
{
  return helper (42);
}

int
call_var (int y)
{
  return helper (y);
}

/* { dg-final { scan-ipa-dump "size:0 time:0\\.0+ nonspec time:8\\." "inline" } } */
