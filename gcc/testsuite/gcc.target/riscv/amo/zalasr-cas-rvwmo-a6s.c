/* { dg-do compile } */
/* { dg-skip-if "assembly scan" { *-*-* } { "-flto" "-flto=*" } } */
/* { dg-options "-O2" } */
/* { dg-additional-options "-march=rv32gc_zabha_zacas_zalasr -mabi=ilp32d" { target rv32 } } */
/* { dg-additional-options "-march=rv64gc_zabha_zacas_zalasr -mabi=lp64d" { target rv64 } } */
/* Match the size suffix to the function that issued the CAS.  */
/* { dg-final { scan-assembler-times {(?n)^cas_([bhw])\w*:\n([.\t].*\n)*\tamocas\.\1\.aqrl\t} 24 } } */
/* { dg-final { scan-assembler-times {(?n)^cas_long_\w+:\n([.\t].*\n)*\tamocas\.d\.aqrl\t} 8 { target rv64 } } } */
/* { dg-final { scan-assembler-not {(?n)\tamocas\.[^\n]*\n([.\t].*\n)*\tamocas\.} } } */
/* Each required fence must immediately precede its own CAS.  */
/* { dg-final { scan-assembler-times {(?n)^cas_[a-z]+_(strong_sc|weak_sc|sync_val|sync_bool):\n([.\t].*\n)*\tfence\trw,rw\n\tamocas\.} 12 { target rv32 } } } */
/* { dg-final { scan-assembler-times {fence\trw,rw} 12 { target rv32 } } } */
/* { dg-final { scan-assembler-times {(?n)^cas_[a-z]+_(strong_sc|weak_sc|sync_val|sync_bool):\n([.\t].*\n)*\tfence\trw,rw\n\tamocas\.} 16 { target rv64 } } } */
/* { dg-final { scan-assembler-times {fence\trw,rw} 16 { target rv64 } } } */

/* Exercise both builtin weak flags with valid success/failure orders.  */

#define CAS_CASE(TYPE, NAME, WEAK, FAILURE) \
int \
NAME (TYPE *mem, TYPE *expected, TYPE desired) \
{ \
  return __atomic_compare_exchange_n (mem, expected, desired, WEAK, \
				      __ATOMIC_SEQ_CST, FAILURE); \
}

#define CAS_TYPE(TYPE, NAME) \
CAS_CASE (TYPE, NAME##_strong_sc, 0, __ATOMIC_SEQ_CST) \
CAS_CASE (TYPE, NAME##_weak_sc, 1, __ATOMIC_SEQ_CST) \
CAS_CASE (TYPE, NAME##_strong_acquire, 0, __ATOMIC_ACQUIRE) \
CAS_CASE (TYPE, NAME##_weak_acquire, 1, __ATOMIC_ACQUIRE) \
CAS_CASE (TYPE, NAME##_strong_relaxed, 0, __ATOMIC_RELAXED) \
CAS_CASE (TYPE, NAME##_weak_relaxed, 1, __ATOMIC_RELAXED) \
TYPE \
NAME##_sync_val (TYPE *mem, TYPE expected, TYPE desired) \
{ \
  return __sync_val_compare_and_swap (mem, expected, desired); \
} \
int \
NAME##_sync_bool (TYPE *mem, TYPE expected, TYPE desired) \
{ \
  return __sync_bool_compare_and_swap (mem, expected, desired); \
}

CAS_TYPE (unsigned char, cas_byte)
CAS_TYPE (unsigned short, cas_halfword)
CAS_TYPE (unsigned int, cas_word)
#if __riscv_xlen == 64
CAS_TYPE (unsigned long, cas_long)
#endif
