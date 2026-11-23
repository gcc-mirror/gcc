/* { dg-do compile } */
/* { dg-skip-if "assembly scan" { *-*-* } { "-flto" "-flto=*" } } */
/* { dg-options "-O2 -dp -march=rv32gc_xtheadmemidx_zalasr_ztso -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -dp -march=rv64gc_xtheadmemidx_zalasr_ztso -mabi=lp64d" { target rv64 } } */
/* { dg-final { scan-assembler {sw\ta1,4\(a0\)} } } */
/* { dg-final { scan-assembler {sw\tzero,4\(a0\)} } } */
/* { dg-final { scan-assembler {sw\.rl\ta1,0\(a0\)[^\n]* l=4\]} } } */

void
store_release_offset (int *p, int value)
{
  __atomic_store_n (p + 1, value, __ATOMIC_RELEASE);
}

void
sync_release_offset (int *p)
{
  __sync_lock_release (p + 1);
}

void
store_seq_cst (int *p, int value)
{
  __atomic_store_n (p, value, __ATOMIC_SEQ_CST);
}
