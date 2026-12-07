/* The result of an atomic operation is assigned to the pointer it operates
   on in a loop.  The call's result is anonymous after inlining, so
   expansion gets the address register as the target.  */
/* { dg-do run } */
/* { dg-require-effective-target sync_int_long } */
/* { dg-options "-O2 -Wno-sync-nand" } */

typedef __UINTPTR_TYPE__ T;
T m[2];

#define A(NAME, CALL) \
static inline T NAME##_1 (T *p) { return CALL; }		\
__attribute__((noipa)) T					\
NAME (T x, int n)						\
{								\
  for (int i = 0; i < n; i++)					\
    x = NAME##_1 ((T *) x);					\
  return x;							\
}

#define O ((T) &m[1])

#ifndef NO_ATOMIC
A (fetch_add, __atomic_fetch_add (p, 1, __ATOMIC_SEQ_CST))
A (fetch_sub, __atomic_fetch_sub (p, 1, __ATOMIC_SEQ_CST))
A (fetch_and, __atomic_fetch_and (p, 1, __ATOMIC_SEQ_CST))
A (fetch_xor, __atomic_fetch_xor (p, 1, __ATOMIC_SEQ_CST))
A (fetch_or, __atomic_fetch_or (p, 1, __ATOMIC_SEQ_CST))
A (fetch_nand, __atomic_fetch_nand (p, 1, __ATOMIC_SEQ_CST))
A (add_fetch, __atomic_add_fetch (p, 1, __ATOMIC_SEQ_CST))
A (sub_fetch, __atomic_sub_fetch (p, 1, __ATOMIC_SEQ_CST))
A (and_fetch, __atomic_and_fetch (p, 1, __ATOMIC_SEQ_CST))
A (xor_fetch, __atomic_xor_fetch (p, 1, __ATOMIC_SEQ_CST))
A (or_fetch, __atomic_or_fetch (p, 1, __ATOMIC_SEQ_CST))
A (nand_fetch, __atomic_nand_fetch (p, 1, __ATOMIC_SEQ_CST))
A (exchange, __atomic_exchange_n (p, 3, __ATOMIC_SEQ_CST))
A (compare_exchange,
   ({ T e = O;
      __atomic_compare_exchange_n (p, &e, 3, 0, __ATOMIC_SEQ_CST,
				   __ATOMIC_SEQ_CST);
      e; }))
#endif
#ifndef NO_SYNC
A (sync_fetch_and_add, __sync_fetch_and_add (p, 1))
A (sync_fetch_and_sub, __sync_fetch_and_sub (p, 1))
A (sync_fetch_and_and, __sync_fetch_and_and (p, 1))
A (sync_fetch_and_xor, __sync_fetch_and_xor (p, 1))
A (sync_fetch_and_or, __sync_fetch_and_or (p, 1))
A (sync_fetch_and_nand, __sync_fetch_and_nand (p, 1))
A (sync_add_and_fetch, __sync_add_and_fetch (p, 1))
A (sync_sub_and_fetch, __sync_sub_and_fetch (p, 1))
A (sync_and_and_fetch, __sync_and_and_fetch (p, 1))
A (sync_xor_and_fetch, __sync_xor_and_fetch (p, 1))
A (sync_or_and_fetch, __sync_or_and_fetch (p, 1))
A (sync_nand_and_fetch, __sync_nand_and_fetch (p, 1))
A (sync_lock_test_and_set, __sync_lock_test_and_set (p, 3))
A (sync_val_compare_and_swap, __sync_val_compare_and_swap (p, O, 3))
#endif

#define C(FN, NEWM, RET) \
  m[0] = O;							\
  m[1] = 0x55;							\
  if (FN ((T) &m[0], 1) != (T) (RET) || m[0] != (T) (NEWM)	\
      || m[1] != 0x55)						\
    __builtin_abort ();

int
main (void)
{
#ifdef SKIP
  if (SKIP)
    return 0;
#endif
#ifndef NO_ATOMIC
  C (fetch_add, O + 1, O)
  C (fetch_sub, O - 1, O)
  C (fetch_and, O & 1, O)
  C (fetch_xor, O ^ 1, O)
  C (fetch_or, O | 1, O)
  C (fetch_nand, ~(O & 1), O)
  C (add_fetch, O + 1, O + 1)
  C (sub_fetch, O - 1, O - 1)
  C (and_fetch, O & 1, O & 1)
  C (xor_fetch, O ^ 1, O ^ 1)
  C (or_fetch, O | 1, O | 1)
  C (nand_fetch, ~(O & 1), ~(O & 1))
  C (exchange, 3, O)
  C (compare_exchange, 3, O)
#endif
#ifndef NO_SYNC
  C (sync_fetch_and_add, O + 1, O)
  C (sync_fetch_and_sub, O - 1, O)
  C (sync_fetch_and_and, O & 1, O)
  C (sync_fetch_and_xor, O ^ 1, O)
  C (sync_fetch_and_or, O | 1, O)
  C (sync_fetch_and_nand, ~(O & 1), O)
  C (sync_add_and_fetch, O + 1, O + 1)
  C (sync_sub_and_fetch, O - 1, O - 1)
  C (sync_and_and_fetch, O & 1, O & 1)
  C (sync_xor_and_fetch, O ^ 1, O ^ 1)
  C (sync_or_and_fetch, O | 1, O | 1)
  C (sync_nand_and_fetch, ~(O & 1), ~(O & 1))
  C (sync_lock_test_and_set, 3, O)
  C (sync_val_compare_and_swap, 3, O)
#endif
  return 0;
}
