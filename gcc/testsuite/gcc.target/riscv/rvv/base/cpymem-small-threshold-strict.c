/* { dg-do compile { target rv64 } } */
/* { dg-skip-if "" { *-*-* } { "-O" "-O0" "-O1" "-Og" "-Os" "-Oz" "-Ofast" "-flto" "-flto=*" } } */
/* { dg-options "-O2 -march=rv64gcv_zvl256b -mabi=lp64d -mtune=generic-ooo -mstrict-align -mstringop-strategy=vector --param=memcpy-size-threshold=6" } */
/* { dg-final { check-function-bodies "**" "" } } */

void
copy_2 (char *dst, const char *src)
{
  __builtin_memcpy (dst, src, 2);
}

/*
** copy_7:
**  li\s+a2,7
**  tail\s+memcpy(?:@plt)?
*/
void
copy_7 (char *dst, const char *src)
{
  __builtin_memcpy (dst, src, 7);
}

/* The two-byte copy may use scalar or vector byte accesses.  */
/* { dg-final { scan-assembler {\t(lbu|vle8\.v)\t} } } */
/* { dg-final { scan-assembler {\t(sb|vse8\.v)\t} } } */
/* { dg-final { scan-assembler-not {\t(l[whd]u?|s[whd]|v[ls]e(16|32|64)\.v)\t} } } */
/* { dg-final { scan-assembler-times {\t(call|tail)\tmemcpy} 1 } } */
