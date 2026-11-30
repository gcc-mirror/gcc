/* { dg-do compile { target { ! riscv_abi_e } } } */
/* { dg-skip-if "" { *-*-* } { "-O" "-O0" "-O1" "-O3" "-Og" "-Os" "-Oz" "-Ofast" "-flto" "-flto=*" } } */
/* { dg-options "-O2 -mtune=generic-ooo -mno-strict-align -mstringop-strategy=scalar --param=memcpy-size-threshold=6" } */
/* { dg-final { check-function-bodies "**" "" } } */

void
copy_6 (void *dst, const void *src)
{
  __builtin_memcpy (dst, src, 6);
}

/*
** copy_7:
**  ...
**  tail\s+memcpy(?:@plt)?
*/
void
copy_7 (void *dst, const void *src)
{
  dst = __builtin_assume_aligned (dst, 8);
  src = __builtin_assume_aligned (src, 8);
  __builtin_memcpy (dst, src, 7);
}

/* An overlapping copy uses the independent memmove threshold.  */
void
move_7 (void *dst, const void *src)
{
  __builtin_memmove (dst, src, 7);
}

/* { dg-final { scan-assembler-times {\t(call|tail)\tmemcpy} 1 } } */
/* { dg-final { scan-assembler-not {\t(call|tail)\tmemmove} } } */
