/* { dg-do assemble } */
/* { dg-options "-O2 -march=rv64gc_zicbop -mabi=lp64d -save-temps" { target { rv64 } } } */
/* { dg-options "-O2 -march=rv32gc_zicbop -mabi=ilp32d -save-temps" { target { rv32 } } } */

/* With 1c6bee45, address values can be temporarily held in FPRs.
   Incomplete address validation and constraints allowed reload or late
   combine to use an FPR as the address base, triggering an ICE.  */

void
atomic_from_fpr (unsigned long *p)
{
  __asm__ ("" : "+f" (p));
  __atomic_fetch_add (p, 1, __ATOMIC_RELAXED);
}

void
prefetch_from_fpr (char *p)
{
  __asm__ ("" : "+f" (p));
  __builtin_prefetch (p + 64, 0, 3);
}

/* Inline asm must get the address check through the A constraint.  */
void
asm_clear (int *p)
{
  __asm__ ("" : "+f" (p));
  __asm__ volatile ("amoswap.w zero,zero,%0" : "+A" (*p));
}

/* { dg-final { scan-assembler-times {\tamoadd\.[wd]\t} 1 } } */
/* { dg-final { scan-assembler-times {\tprefetch\.r\t} 1 } } */
/* { dg-final { scan-assembler-times {amoswap\.w} 1 } } */
