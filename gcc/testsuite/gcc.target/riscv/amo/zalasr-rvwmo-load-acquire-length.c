/* { dg-do compile } */
/* { dg-skip-if "assembly scan" { *-*-* } { "-flto" "-flto=*" } } */
/* { dg-options "-O2 -dp -march=rv32gc_zalasr -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -dp -march=rv64gc_zalasr -mabi=lp64d" { target rv64 } } */
/* { dg-final { scan-assembler {lw\.aq\t[^\n]* l=4\]} } } */

int
load_acquire (const int *p)
{
  return __atomic_load_n (p, __ATOMIC_ACQUIRE);
}
