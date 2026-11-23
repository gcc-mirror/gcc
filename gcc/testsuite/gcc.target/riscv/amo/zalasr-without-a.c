/* { dg-do compile { target rv64 } } */
/* { dg-skip-if "assembly scan" { *-*-* } { "-flto" "-flto=*" } } */
/* { dg-options "-O2 -march=rv64i_zalasr -mabi=lp64" } */
/* { dg-final { scan-assembler-times "lw\\.aq\\t" 1 } } */
/* { dg-final { scan-assembler-times "sw\\.rl\\t" 1 } } */

#if !defined (__riscv_zalasr) || __riscv_zalasr != 1000000
#error "Zalasr 1.0 is required"
#endif

#ifdef __riscv_a
#error "The A extension must remain disabled"
#endif

int
load_acquire (int *p)
{
  return __atomic_load_n (p, __ATOMIC_ACQUIRE);
}

void
store_release_zero (int *p)
{
  __atomic_store_n (p, 0, __ATOMIC_RELEASE);
}
