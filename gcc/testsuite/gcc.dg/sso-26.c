/* PR middle-end/127926 */

/* { dg-do run } */
/* { dg-options "-O" } */

struct __attribute__((scalar_storage_order("big-endian"))) S
{
  unsigned a : 5;
};

__attribute__((noipa)) unsigned f (void)
{
  struct S s;
  __builtin_memset (&s, 0x5a, sizeof s);
  return s.a;   /* top 5 bits of 0x5a = 11 */
}

int main (void)
{
  if (f () != 11)
    __builtin_abort ();
  return 0;
}
