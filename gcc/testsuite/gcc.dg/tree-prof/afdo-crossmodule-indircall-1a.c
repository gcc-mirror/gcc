#ifdef DOJOB
typedef int (*fn_t) (int);

__attribute__ ((noinline))
int
global_target (int x)
{
  return (x * 3) ^ 7;
}

__attribute__ ((noinline))
static int
static_target (int x)
{
  return (x * 5) ^ 11;
}

fn_t volatile global_fn = global_target;
fn_t volatile static_fn = static_target;
#else
int
main (void)
{
  return 0;
}
#endif
