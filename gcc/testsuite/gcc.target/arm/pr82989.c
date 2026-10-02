/* PR target/82989.  */
/* { dg-do compile } */
/* { dg-require-effective-target arm_neon_ok } */
/* { dg-options "-O2" } */
/* { dg-add-options arm_neon } */

typedef unsigned long long uint64_t;

void f_shr_imm (uint64_t *a)
{
  *a += *a >> 32;
}

void f_shr_reg (uint64_t *a, uint64_t b)
{
  *a += *a >> b;
}

void f_shl_imm (uint64_t *a)
{
  *a += *a << 32;
}

void f_shl_reg (uint64_t *a, uint64_t b)
{
  *a += *a << b;
}
/* { dg-final { scan-assembler-not "vshl*" } } */
/* { dg-final { scan-assembler-not "vshr*" } } */
/* { dg-final { scan-assembler-not "vmov*" } } */
