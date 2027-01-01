#ifdef DOJOB
extern volatile int sink;
extern volatile int extra_cond;

typedef void (*fn_t) (int);
extern volatile fn_t g1;
extern volatile fn_t g2;

#ifdef _PROFILE_USE
#define F2_LINKAGE __attribute__((noinline, weak))
#else
#define F2_LINKAGE __attribute__((noinline)) static
#endif

F2_LINKAGE void
f2 (fn_t fn, int x)
{
  fn (x);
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
  fn_t a = g1;
  fn_t b = g2;
  for (int i = 0; i < 800; i++)
    f2 (a, i);
  for (int i = 0; i < 200; i++)
    f2 (b, i);
}
#else
int
main (void)
{
  return 0;
}
#endif
