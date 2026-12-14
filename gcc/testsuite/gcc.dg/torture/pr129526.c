/* { dg-do compile } */

#ifdef __x86_64__
#define SEG __seg_gs
#elif defined __i386__
#define SEG __seg_fs
#else
#define SEG
#endif

void
f (_Complex double SEG *p, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = 0;
}
