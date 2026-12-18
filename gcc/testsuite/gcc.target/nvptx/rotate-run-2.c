/* { dg-do run } */
/* { dg-options "-O2" } */

#include "rotate-2.c"

#define ASSERT(EXPR)				\
  do						\
    {						\
      if (!(EXPR))				\
	__builtin_abort ();			\
    } while (0)

int
main (void)
{
  ASSERT (rotl_min (0x12345678, 8) == 0x34567812);
  ASSERT (rotl_min (0x12345678, 8 + 32) == 0x12345678);

  ASSERT (rotr_min (0x12345678, 8) == 0x78123456);
  ASSERT (rotr_min (0x12345678, 8 + 32) == 0x12345678);

  return 0;
}
