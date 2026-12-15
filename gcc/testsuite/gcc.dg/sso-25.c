/* PR middle-end/127926 */

/* { dg-do run } */
/* { dg-options "-O" } */

struct __attribute__((scalar_storage_order("big-endian"))) S
{
  unsigned int a;
  unsigned int pad[15];
};

static const unsigned char src[64] = { 0x11, 0x22, 0x33, 0x44 };

__attribute__ ((noipa)) unsigned int f (struct S *p)
{
  __builtin_memcpy (p, src, 64);
  return p->a;
}

int main (void)
{
  struct S s;
  if (f(&s) != 0x11223344)
    __builtin_abort ();
  return 0;
}
