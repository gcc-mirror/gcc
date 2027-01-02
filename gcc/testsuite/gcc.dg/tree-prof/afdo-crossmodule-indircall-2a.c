#ifdef DOJOB
typedef int (*fn_t) (int);

__attribute__ ((noinline))
static int
dup_target (int x)
{
  return x * 3 + 1;
}

fn_t volatile fn_a = dup_target;
#else
int
main (void)
{
  return 0;
}
#endif
