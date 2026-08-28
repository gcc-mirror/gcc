/* { dg-do run } */
/* { dg-options "-O2 -fdump-tree-forwprop1-details" } */

typedef __UINT64_TYPE__ uint64_t;

/* The low carry of BAD1 and BAD2 adds two cross-half products of the same
   orientation instead of xh*yl + xl*yh, so they are not the high part of
   x * y.  GOOD uses a second copy of the real cross sum and is.  BAD3 is
   BAD1 with the low carry as a branch.  SQUARE is GOOD with y = x.  */

#define MULH(NAME, Y, CROSS, LOW_CARRY)					\
__attribute__((noipa)) uint64_t						\
NAME (uint64_t x, uint64_t y)						\
{									\
  uint64_t x_hi = x >> 32, x_lo = x & 0xFFFFFFFFUL;			\
  uint64_t y_hi = (Y) >> 32, y_lo = (Y) & 0xFFFFFFFFUL;		\
  uint64_t lolo = x_lo * y_lo;						\
  uint64_t hilo = x_hi * y_lo;						\
  uint64_t lohi = x_lo * y_hi;						\
  uint64_t hilo2 = x_hi * y_lo;						\
  uint64_t lohi2 = x_lo * y_hi;						\
  uint64_t hihi = x_hi * y_hi;						\
  uint64_t cross_sum = hilo + lohi;					\
  uint64_t cross_cmp = cross_sum < hilo;				\
  uint64_t cross_carry = cross_cmp << 32;				\
  uint64_t cross2 = CROSS;						\
  uint64_t cross2_shifted = cross2 << 32;				\
  uint64_t low_result = lolo + cross2_shifted;				\
  uint64_t high = hihi + (cross_sum >> 32) + cross_carry;		\
  LOW_CARRY;								\
  return high;								\
}

#define ADD_CARRY high += low_result < cross2_shifted
#define IF_CARRY if (low_result < cross2_shifted) high++

MULH (bad1, y, hilo + hilo2, ADD_CARRY)
MULH (bad2, y, lohi + lohi2, ADD_CARRY)
MULH (bad3, y, hilo + hilo2, IF_CARRY)
MULH (good, y, hilo2 + lohi2, ADD_CARRY)
MULH (square, x, hilo2 + lohi2, ADD_CARRY)

int
main (void)
{
  if (bad1 (0xffffffffffffffffull, 0xffffffffull) != 0xffffffffull)
    __builtin_abort ();
  if (bad2 (0xffffffffull, 0xffffffffffffffffull) != 0xffffffffull)
    __builtin_abort ();
  if (bad3 (0xffffffffffffffffull, 0xffffffffull) != 0xffffffffull)
    __builtin_abort ();
  if (good (0xffffffffffffffffull, 0xffffffffull) != 0xfffffffeull)
    __builtin_abort ();
  if (square (0xffffffffffffffffull, 0) != 0xfffffffffffffffeull)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "Long multiplication high part folded" 2 "forwprop1" { target int128 } } } */
/* { dg-final { scan-tree-dump-times "Long multiplication high part folded" 0 "forwprop1" { target { ! int128 } } } } */
