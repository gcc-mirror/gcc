/* { dg-do run { target mmap } } */

#include <sys/mman.h>
#ifndef MAP_ANONYMOUS
#define MAP_ANONYMOUS MAP_ANON
#endif

#define BASE 0x20000000UL
#define W ((volatile unsigned int *) (BASE + 0xa04000))

__attribute__ ((noipa)) void
st (unsigned int i, unsigned int v)
{
  W[i >> 1] = v;
}

__attribute__ ((noipa)) unsigned int
ld (unsigned int i)
{
  return W[i];
}

__attribute__ ((noipa)) void
stp (unsigned char *p, unsigned char v)
{
  p[0x1234567] = v;
}

__attribute__ ((noipa)) unsigned char
ldp (unsigned char *p)
{
  return p[0x1234567];
}

int
main ()
{
  unsigned char *p = mmap ((void *) BASE, 0x2000000, PROT_READ | PROT_WRITE,
			   MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
  if (p != (unsigned char *) BASE)
    return 0;
  for (unsigned int i = 0; i < 64; i++)
    st (i, i * 3);
  for (unsigned int i = 0; i < 32; i++)
    if (ld (i) != (2 * i + 1) * 3)
      __builtin_abort ();
  stp (p, 0x5a);
  if (ldp (p) != 0x5a || p[0x1234567] != 0x5a || p[0x1234566] != 0)
    __builtin_abort ();
  return 0;
}
