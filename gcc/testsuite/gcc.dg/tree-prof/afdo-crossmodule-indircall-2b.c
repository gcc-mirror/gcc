#ifdef DOJOB
typedef int (*fn_t) (int);

__attribute__ ((noinline))
static int
dup_target (int x)
{
  return x * 7 + 2;
}

fn_t volatile fn_b = dup_target;
#else
int
main (void)
{
  return 0;
}
#endif
