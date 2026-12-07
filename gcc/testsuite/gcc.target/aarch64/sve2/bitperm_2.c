/* { dg-do run { target aarch64_sve2_bitperm_hw } } */
/* { dg-options "-O2 -march=armv8.5-a+sve2-bitperm" } */

#define main do_main

#include "../../../c-c++-common/builtin-bitcompressg-1.c"

#undef main

int
main ()
{
  do_main ();
  return 0;
}
