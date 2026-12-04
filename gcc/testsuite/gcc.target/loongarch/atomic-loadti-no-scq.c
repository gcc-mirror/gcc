/* { dg-do compile { target { loongarch64*-*-* } } } */
/* { dg-options "-O2 -mlsx -mno-scq" } */
/* { dg-final { scan-assembler-not "vld" } } */
/* { dg-final { scan-assembler "__atomic_load_16" } } */

typedef unsigned __int128 u128;

u128
load_u128 (u128 *ptr)
{
  return __atomic_load_n (ptr, __ATOMIC_RELAXED);
}
