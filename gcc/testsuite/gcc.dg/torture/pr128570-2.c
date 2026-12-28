/* PR rtl-optimization/128570 */
/* { dg-do run { target { i?86-*-* x86_64-*-* aarch64*-*-* } } } */

#if defined __aarch64__
#define REG "x19"
#define COPY "mov\t%0, %1"
#define ONE "mov\tx19, 0\n\tmov\t%0, 1"
#else
#define REG "ecx"
#define COPY "mov{l\t%1, %0|\t%0, %1}"
#define ONE "xor{l\t%%ecx, %%ecx|\tecx, ecx}\n\tmov{l\t$1, %0|\t%0, 1}"
#endif

__attribute__((noipa)) int
f (int n, int x, int y)
{
  int s = 0;
  register int r __asm__ (REG) = x;
  do
    {
      int t, v;
      __asm__ (COPY : "=r" (t) : "r" (r));
      s += t;
      __asm__ (ONE : "=r" (v) : : REG);
      s += v;
      r = y;
    }
  while (--n);
  return s;
}

int
main ()
{
  if (f (3, 100, 10) != 123)
    __builtin_abort ();
  return 0;
}
