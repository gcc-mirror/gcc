/* Runtime check of double-word three-way comparisons against constants
   (TImode on 64-bit, DImode on 32-bit), signed and unsigned.  Constants
   whose low half is 0 or -1 let one of the two compares collapse to a
   compare of the high halves only.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#ifdef __SIZEOF_INT128__
typedef __int128 S;
typedef unsigned __int128 U;
typedef unsigned long long UH;
#else
typedef long long S;
typedef unsigned long long U;
typedef unsigned int UH;
#endif

#define HALF (sizeof (U) * 4)
#define BITS (sizeof (U) * 8)
#define LOW (((U) 1 << HALF) - 1)

#define C0 ((U) 0)
#define C1 ((U) -1)
#define C2 ((U) 1 << HALF)
#define C3 (-((U) 1 << HALF))
#define C4 (((U) 5 << HALF) | LOW)
#define C5 ((U) 5 << HALF)
/* High halves at or just past the limits of a sign-extended 32-bit
   immediate.  */
#define C6 ((U) 0x80000000 << HALF)
#define C7 (((U) 0x80000000 << HALF) | LOW)
#define C8 (-((U) 0x80000000 << HALF))
/* Generic low halves.  */
#define C9 (((U) 3 << HALF) | 7)
#define C10 (((U) 3 << HALF) | (U) 0x123456789ULL)
/* Small constants, which stay immediates in both halves on 64-bit
   too.  */
#define C11 ((U) 7)
#define C12 ((U) -7)
/* High halves at the largest valid sign-extended 32-bit immediate and
   just below the smallest one.  */
#define C13 ((U) 0x7fffffff << HALF)
#define C14 (-((U) 0x80000001 << HALF))
#define C15 (((U) 0x7fffffff << HALF) | LOW)
#define C16 ((-((U) 0x80000001 << HALF)) | LOW)

/* Both operand orders of the conditional, as they are canonicalized
   differently for constants.  */
#define TEST(N)								\
  __attribute__((noipa)) int						\
  slt##N (S a) { return a < (S) C##N ? -1 : a > (S) C##N ? 1 : 0; }	\
  __attribute__((noipa)) int						\
  sgt##N (S a) { return a > (S) C##N ? 1 : a < (S) C##N ? -1 : 0; }	\
  __attribute__((noipa)) int						\
  ult##N (U a) { return a < C##N ? -1 : a > C##N ? 1 : 0; }		\
  __attribute__((noipa)) int						\
  ugt##N (U a) { return a > C##N ? 1 : a < C##N ? -1 : 0; }

TEST (0)
TEST (1)
TEST (2)
TEST (3)
TEST (4)
TEST (5)
TEST (6)
TEST (7)
TEST (8)
TEST (9)
TEST (10)
TEST (11)
TEST (12)
TEST (13)
TEST (14)
TEST (15)
TEST (16)

#define ENTRY(N) { slt##N, sgt##N, ult##N, ugt##N, C##N }

static const struct
{
  int (*slt) (S);
  int (*sgt) (S);
  int (*ult) (U);
  int (*ugt) (U);
  U c;
} tests[] = { ENTRY (0), ENTRY (1), ENTRY (2), ENTRY (3), ENTRY (4),
	      ENTRY (5), ENTRY (6), ENTRY (7), ENTRY (8), ENTRY (9),
	      ENTRY (10), ENTRY (11), ENTRY (12), ENTRY (13), ENTRY (14),
	      ENTRY (15), ENTRY (16) };

/* Reference: compare the halves one at a time.  */
__attribute__((noipa)) int
uref (U a, U b)
{
  UH ah = a >> HALF, bh = b >> HALF, al = a, bl = b;
  if (ah != bh)
    return ah < bh ? -1 : 1;
  if (al != bl)
    return al < bl ? -1 : 1;
  return 0;
}

/* Flipping the sign bit maps the signed order to the unsigned one.  */
__attribute__((noipa)) int
sref (U a, U b)
{
  U sign = (U) 1 << (BITS - 1);
  return uref (a ^ sign, b ^ sign);
}

#define NEAR(C) (C) - 1, (C), (C) + 1

int
main (void)
{
  U v[] = { NEAR (C0), NEAR (C1), NEAR (C2), NEAR (C3), NEAR (C4), NEAR (C5),
	    NEAR (C6), NEAR (C7), NEAR (C8), NEAR (C9), NEAR (C10),
	    NEAR (C11), NEAR (C12), NEAR (C13), NEAR (C14), NEAR (C15),
	    NEAR (C16),
	    NEAR ((U) 1 << (HALF - 1)), NEAR ((U) 1 << (BITS - 1)),
	    NEAR (((U) 1 << (BITS - 1)) | ((U) 1 << HALF)),
	    NEAR ((U) 4 << HALF), NEAR ((U) 6 << HALF), NEAR (-((U) 2 << HALF)),
	    2, (U) -3 };

  for (unsigned i = 0; i < sizeof tests / sizeof tests[0]; i++)
    for (unsigned j = 0; j < sizeof v / sizeof v[0]; j++)
      {
	int s = sref (v[j], tests[i].c);
	int u = uref (v[j], tests[i].c);
	if (tests[i].slt ((S) v[j]) != s || tests[i].sgt ((S) v[j]) != s
	    || tests[i].ult (v[j]) != u || tests[i].ugt (v[j]) != u)
	  __builtin_abort ();
      }
  return 0;
}
