/* PR target/129918 */
/* { dg-do run } */
/* { dg-require-effective-target int32plus } */
/* { dg-require-effective-target size20plus } */

/* The index and the result can share a register.  The load must use the
   index from before the decrement; both elements are inside the arrays.  */

__UINTPTR_TYPE__ b, base;
char c;
unsigned int a[2] = { 10, 20 };
unsigned short h[0x10000] = { 10 };

__attribute__ ((noipa)) unsigned int
f (void)
{
  __UINTPTR_TYPE__ i = b;
  unsigned int x = *(unsigned int *) (base + i * sizeof (int));
  c = 1;
  unsigned int j = i;
  if (j == 0)
    j = x;
  else
    j--;
  return j;
}

__attribute__ ((noipa)) unsigned short
g (void)
{
  __UINTPTR_TYPE__ i = b;
  unsigned short x = h[i];
  c = 1;
  unsigned short j = i;
  if (j == 0)
    j = x;
  else
    j--;
  return j;
}

int
main (void)
{
  /* h[0], not h[0xffff].  */
  if (g () != 10)
    __builtin_abort ();
#ifdef __LP64__
  /* The low 32 bits of the index are zero: a[1], not a[0].  */
  b = 1UL << 32;
  base = (__UINTPTR_TYPE__) &a[1] - b * sizeof (int);
  if (f () != 20)
    __builtin_abort ();
#endif
  b = 5;
  base = (__UINTPTR_TYPE__) a - b * sizeof (int);
  if (f () != 4 || g () != 4)
    __builtin_abort ();
  return 0;
}
