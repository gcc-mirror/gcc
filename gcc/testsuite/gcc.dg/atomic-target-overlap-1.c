/* The result of an atomic operation is assigned to the value operand in a
   loop, so expansion gets the same pseudo as target and value.  */
/* { dg-do run } */
/* { dg-require-effective-target sync_int_long } */
/* { dg-options "-O2 -Wno-sync-nand" } */

#ifndef T
#define T unsigned int
#endif

T m;

#define A(NAME, BUILTIN) \
__attribute__((noipa)) T					\
NAME (T x, int n)						\
{								\
  for (int i = 0; i < n; i++)					\
    x = BUILTIN (&m, x, __ATOMIC_SEQ_CST);			\
  return x;							\
}

#define S(NAME, BUILTIN) \
__attribute__((noipa)) T					\
NAME (T x, int n)						\
{								\
  for (int i = 0; i < n; i++)					\
    x = BUILTIN (&m, x);					\
  return x;							\
}

#ifndef NO_ATOMIC
A (fetch_add, __atomic_fetch_add)
A (fetch_sub, __atomic_fetch_sub)
A (fetch_and, __atomic_fetch_and)
A (fetch_xor, __atomic_fetch_xor)
A (fetch_or, __atomic_fetch_or)
A (fetch_nand, __atomic_fetch_nand)
A (add_fetch, __atomic_add_fetch)
A (sub_fetch, __atomic_sub_fetch)
A (and_fetch, __atomic_and_fetch)
A (xor_fetch, __atomic_xor_fetch)
A (or_fetch, __atomic_or_fetch)
A (nand_fetch, __atomic_nand_fetch)
A (exchange, __atomic_exchange_n)
#endif
#ifndef NO_SYNC
S (sync_fetch_and_add, __sync_fetch_and_add)
S (sync_fetch_and_sub, __sync_fetch_and_sub)
S (sync_fetch_and_and, __sync_fetch_and_and)
S (sync_fetch_and_xor, __sync_fetch_and_xor)
S (sync_fetch_and_or, __sync_fetch_and_or)
S (sync_fetch_and_nand, __sync_fetch_and_nand)
S (sync_add_and_fetch, __sync_add_and_fetch)
S (sync_sub_and_fetch, __sync_sub_and_fetch)
S (sync_and_and_fetch, __sync_and_and_fetch)
S (sync_xor_and_fetch, __sync_xor_and_fetch)
S (sync_or_and_fetch, __sync_or_and_fetch)
S (sync_nand_and_fetch, __sync_nand_and_fetch)
S (sync_lock_test_and_set, __sync_lock_test_and_set)

__attribute__((noipa)) T
sync_val_compare_and_swap (T x, int n)
{
  for (int i = 0; i < n; i++)
    x = __sync_val_compare_and_swap (&m, 0x16, x);
  return x;
}
#endif

#define C(FN, NEWM, RET) \
  m = 0x16;							\
  if (FN (3, 1) != (T) (RET) || m != (T) (NEWM))		\
    __builtin_abort ();

int
main (void)
{
#ifdef SKIP
  if (SKIP)
    return 0;
#endif
#ifndef NO_ATOMIC
  C (fetch_add, 0x19, 0x16)
  C (fetch_sub, 0x13, 0x16)
  C (fetch_and, 0x2, 0x16)
  C (fetch_xor, 0x15, 0x16)
  C (fetch_or, 0x17, 0x16)
  C (fetch_nand, ~0x2, 0x16)
  C (add_fetch, 0x19, 0x19)
  C (sub_fetch, 0x13, 0x13)
  C (and_fetch, 0x2, 0x2)
  C (xor_fetch, 0x15, 0x15)
  C (or_fetch, 0x17, 0x17)
  C (nand_fetch, ~0x2, ~0x2)
  C (exchange, 3, 0x16)
#endif
#ifndef NO_SYNC
  C (sync_fetch_and_add, 0x19, 0x16)
  C (sync_fetch_and_sub, 0x13, 0x16)
  C (sync_fetch_and_and, 0x2, 0x16)
  C (sync_fetch_and_xor, 0x15, 0x16)
  C (sync_fetch_and_or, 0x17, 0x16)
  C (sync_fetch_and_nand, ~0x2, 0x16)
  C (sync_add_and_fetch, 0x19, 0x19)
  C (sync_sub_and_fetch, 0x13, 0x13)
  C (sync_and_and_fetch, 0x2, 0x2)
  C (sync_xor_and_fetch, 0x15, 0x15)
  C (sync_or_and_fetch, 0x17, 0x17)
  C (sync_nand_and_fetch, ~0x2, ~0x2)
  C (sync_lock_test_and_set, 3, 0x16)
  C (sync_val_compare_and_swap, 3, 0x16)
#endif
  return 0;
}
