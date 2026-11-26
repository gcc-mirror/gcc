/* { dg-do assemble } */
/* { dg-skip-if "assembly scan" { *-*-* } { "-flto" "-flto=*" } } */
/* { dg-options "-O2 -save-temps -march=rv32gc_ztso_xtheadmemidx -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -save-temps -march=rv64gc_ztso_xtheadmemidx -mabi=lp64d" { target rv64 } } */
/* { dg-final { scan-assembler {lw\ta0,4\(a0\)} } } */
/* { dg-final { scan-assembler {lhu\ta0,0\([a-z0-9]+\)} } } */
/* { dg-final { scan-assembler {sw\ta2,0\([a-z0-9]+\)} } } */

int
load_offset (const int *p)
{
  return __atomic_load_n (p + 1, __ATOMIC_RELAXED);
}

unsigned long
load_index (const unsigned short *p, unsigned long i)
{
  return __atomic_load_n (p + i, __ATOMIC_RELAXED);
}

/* PR target/127503.  */
const long *
load_postinc (const long *p, long *value)
{
  *value = __atomic_load_n (p, __ATOMIC_RELAXED);
  return p + 1;
}

void
store_index (int *p, unsigned long i, int value)
{
  __atomic_store_n (p + i, value, __ATOMIC_RELAXED);
}
