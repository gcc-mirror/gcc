/* PR rtl-optimization/128570 */
/* { dg-do run { target { i?86-*-* x86_64-*-* aarch64*-*-* } } } */

#if defined __aarch64__
#define LOAD "ldr\t%w0, [%1]"
#define INC "ldr\t%w0, [%1]\n\tadd\t%w0, %w0, 1\n\tstr\t%w0, [%1]\n\tmov\t%w0, 0"
#else
#define LOAD "mov{l\t(%1), %0|\t%0, DWORD PTR [%1]}"
#define INC "add{l\t$1, (%1)|\tDWORD PTR [%1], 1}\n\txor{l\t%0, %0|\t%0, %0}"
#endif

int g;

__attribute__((noipa)) int
f (int n, int *p)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      int v;
      __asm__ (LOAD : "=r" (v) : "r" (p) : "memory");
      s += v;
      g++;
    }
  return s;
}

__attribute__((noipa)) int
h (int n, int *p)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      int v;
      s += g;
      __asm__ (INC : "=&r" (v) : "r" (p) : "memory");
      s += v;
    }
  return s;
}

int
main ()
{
  if (f (3, &g) != 3 || g != 3)
    __builtin_abort ();
  g = 0;
  if (h (3, &g) != 3 || g != 3)
    __builtin_abort ();
  return 0;
}
