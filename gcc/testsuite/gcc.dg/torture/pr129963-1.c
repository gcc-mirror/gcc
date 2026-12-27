/* PR rtl-optimization/129963 */
/* { dg-do run } */

/* A cmov loads even when the loaded value is not used, so the load must keep
   j in its address.  With k == 0, dropping j loads from address 0.  */

typedef __UINTPTR_TYPE__ uptr;
typedef __INTPTR_TYPE__ sptr;

uptr a[1] = { 1 };
unsigned short h[1] = { 2 };
short s[1] = { -3 };
uptr i, k, r;
char c;

__attribute__ ((noipa)) void
f (void)
{
  uptr j = i;
  uptr x = *(uptr *) (j + k);
  c = 1;
  r = j == 0 ? x : j - 1;
}

__attribute__ ((noipa)) uptr
f_zext (uptr j, uptr k)
{
  uptr x = *(unsigned short *) (j + k);
  c = 1;
  return j == 0 ? x : j - 1;
}

__attribute__ ((noipa)) uptr
f_sext (uptr j, uptr k)
{
  uptr x = (sptr) *(short *) (j + k);
  c = 1;
  return j == 0 ? x : j - 1;
}

__attribute__ ((noipa)) uptr
f_plus (uptr j, uptr k, uptr d)
{
  uptr x = *(uptr *) (j + k) + d;
  c = 1;
  return j == 0 ? x : j - 1;
}

int
main (void)
{
  i = (uptr) a;
  f ();
  if (r != (uptr) a - 1)
    __builtin_abort ();
  if (f_zext ((uptr) h, 0) != (uptr) h - 1)
    __builtin_abort ();
  if (f_sext ((uptr) s, 0) != (uptr) s - 1)
    __builtin_abort ();
  if (f_plus ((uptr) a, 0, 7) != (uptr) a - 1)
    __builtin_abort ();
  return 0;
}
