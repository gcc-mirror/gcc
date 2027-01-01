#ifdef DOJOB
extern volatile int sink;
extern volatile int extra_cond;
extern volatile int one;

#ifdef _PROFILE_USE
#define FN_LINKAGE __attribute__((noinline, weak))
#else
#define FN_LINKAGE __attribute__((noinline)) static
#endif

FN_LINKAGE void
f1 (int x)
{
  if (x)
    sink += 1;
  else
    sink += 2;
  if (extra_cond)
    sink += 99;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

FN_LINKAGE void
f2 (int x)
{
  if (x)
    sink += 1;
  else
    sink += 2;
  if (extra_cond)
    sink += 99;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

void
call_tu2 (void)
{
  for (int i = 0; i < 1000; i++)
    {
      f1 (one);
      f2 (one);
    }
}
#else
int
main (void)
{
  return 0;
}
#endif
