/* { dg-options "-O2 -Wauto-profile -fdump-ipa-afdo-details -fdump-tree-einline-details --param early-inlining-insns=1" } */
/* { dg-require-profiling "-fauto-profile" } */

volatile int array[1000];

int
reta (int i)
{
  return array[i];
}

struct wrapptr
{
  int (*ret) (int);
};

int
test (struct wrapptr *p)
{
  int s = 0;
  int (*ret) (int) = p->ret;
  for (int pos = 0; pos < 1000; pos++)
    s += ret (pos);
  return s;
}

int
main (void)
{
  struct wrapptr p = { reta };
  volatile int sink = 0;
  for (int i = 0; i < 2000; i++)
    sink += test (&p);
  return 0;
}

/* { dg-final-use-autofdo { scan-tree-dump "Inlining using auto-profile test" "einline" } } */
/* { dg-final-use-autofdo { scan-tree-dump "Checking indirect call -> direct call" "einline" } } */
/* { dg-final-use-autofdo { scan-ipa-dump-not "Attached indirect call histogram" "afdo" } } */
