/* Final value replacement of a bitwise induction must honour a loop
   whose latch may execute zero times.  */
/* { dg-do run } */

typedef __UINT16_TYPE__ u16;
typedef __UINT32_TYPE__ u32;
typedef __UINT64_TYPE__ u64;

__attribute__((noipa)) u32
f_and (u32 a)
{
  u32 res = ~(u32) 0, j = 0, i = a;
  do
    {
      res &= ~((u32) 1 << j);
      j++;
      i++;
    }
  while (i < a + 21);
  return res;
}

__attribute__((noipa)) u32
f_ior (u32 a)
{
  u32 res = 0, j = 0, i = a;
  do
    {
      res |= (u32) 1 << j;
      j++;
      i++;
    }
  while (i < a + 21);
  return res;
}

__attribute__((noipa)) u64
f_xor (u16 a)
{
  u64 res = 0;
  u32 j = 0;
  u16 i = a;
  do
    {
      res ^= (u64) 1 << j;
      j += 2;
      i++;
    }
  while (i < (u16) (a + 9));
  return res;
}

int
main (void)
{
  if (f_and (0xfffffff0) != 0xfffffffe || f_and (5) != 0xffe00000)
    __builtin_abort ();
  if (f_ior (0xfffffff0) != 1 || f_ior (5) != 0x1fffff)
    __builtin_abort ();
  if (f_xor (0xfffc) != 1 || f_xor (5) != 0x15555)
    __builtin_abort ();
  return 0;
}
