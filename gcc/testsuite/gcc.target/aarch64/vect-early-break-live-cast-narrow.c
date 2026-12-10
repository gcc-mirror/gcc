/* { dg-do run } */
/* { dg-options "-O3 -fgimple -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

/* Keep only the narrowing cast live, while using both halves of the IV
   inside the loop.  Two IV vectors must not force a scalar early-exit
   epilogue: the live-value code repairs the scalar IV and then casts it.  */

__attribute__((noipa))
unsigned __GIMPLE (ssa, startwith ("loop"))
f (const unsigned *a, unsigned long long base)
{
  unsigned i;
  unsigned inext;
  unsigned lo;
  unsigned hi;
  unsigned sum;
  unsigned v;
  unsigned result;
  unsigned long long iv;
  unsigned long long next;
  unsigned long long high;
  unsigned long off;
  const unsigned *p;
__BB(2):
  goto __BB3;
__BB(3, loop_header(1)):
  i_1 = __PHI (__BB2: 0u, __BB5: inext_2);
  iv_3 = __PHI (__BB2: base_4(D), __BB5: next_5);
  lo_6 = (unsigned) iv_3;
  high_7 = iv_3 >> 32;
  hi_8 = (unsigned) high_7;
  sum_9 = lo_6 + hi_8;
  off_10 = (unsigned long) i_1;
  off_11 = off_10 * 4ul;
  p_12 = a_13(D) + off_11;
  v_14 = *p_12;
  if (v_14 == sum_9)
    goto __BB6;
  else
    goto __BB4;
__BB(4):
  next_5 = iv_3 + 3ull;
  inext_2 = i_1 + 1u;
  if (inext_2 < 8u)
    goto __BB5;
  else
    goto __BB7;
__BB(5):
  goto __BB3;
__BB(6):
  result_15 = __PHI (__BB3: lo_6);
  return result_15;
__BB(7):
  result_16 = __PHI (__BB4: lo_6);
  return result_16;
}

int
main (void)
{
  const unsigned none[8] = {0};
  const unsigned first[8] = {4294967294u};
  const unsigned second[8] = {0, 2};
  const unsigned third[8] = {0, 0, 5};
  const unsigned fourth[8] = {0, 0, 0, 8};
  const unsigned next[8] = {0, 0, 0, 0, 11};
  if (f (none, 4294967294ull) != 19
      || f (first, 4294967294ull) != 4294967294u
      || f (second, 4294967294ull) != 1
      || f (third, 4294967294ull) != 4
      || f (fourth, 4294967294ull) != 7
      || f (next, 4294967294ull) != 10)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-tree-dump "rewriting live value for : phi:" "vect" } } */
