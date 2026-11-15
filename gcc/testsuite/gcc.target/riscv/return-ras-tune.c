/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gc -mabi=lp64d -mno-save-restore -fsched-verbose=5 -fdump-rtl-sched2" } */

/* Force an RA restore and change tunes within one translation unit.  */
__attribute__ ((target ("tune=xt-c9501fdvt")))
int with_ras (void)
{
  asm volatile ("" ::: "ra");
  return 1;
}

__attribute__ ((target ("tune=generic")))
int without_ras (void)
{
  asm volatile ("" ::: "ra");
  return 2;
}

/* Optimizing for size must not discard the CPU's RAS setting.  */
__attribute__ ((optimize ("Os"), target ("tune=xt-c9501fdvt")))
int with_ras_size (void)
{
  asm volatile ("" ::: "ra");
  return 3;
}

/* An exception return's handler is not the RAS-predicted caller.  */
__attribute__ ((target ("tune=xt-c9501fdvt")))
void eh_return (long offset, void *handler)
{
  __builtin_eh_return (offset, handler);
}

/* The scheduler's priority table lists the RA restore before and after
   scheduling.  Only the two ordinary RAS returns discount its latency.  */
/* { dg-final { scan-rtl-dump-times {\| +1 \| ra=\[sp[^\n]*generic_ooo_issue} 4 "sched2" } } */
/* { dg-final { scan-rtl-dump {\| +[2-9] \| ra=\[sp[^\n]* alu} "sched2" } } */
/* { dg-final { scan-rtl-dump {\| +[2-9] \| ra=\[sp[^\n]*generic_ooo_issue} "sched2" } } */
