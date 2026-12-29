/* PR target/130050 */
/* { dg-do run } */
/* { dg-options "-O2 -mno-stv" } */

#ifdef __SIZEOF_INT128__
typedef unsigned __int128 D;
#else
typedef unsigned long long D;
#endif
#define BITS (sizeof (D) * __CHAR_BIT__ / 2)
#define HI ((D) 1 << BITS)

struct S1 { D d; int i; };
struct S2 { D d; double x; };

/* The operation leaves the half that is read by *Q unchanged, but its store
   changes the effective type.  */
#define F(NAME, OP, SHIFT)				\
__attribute__((noipa)) int				\
NAME (struct S1 *p, struct S1 *r, struct S2 *q)		\
{							\
  p->d = (D) 7 << BITS | 7;				\
  r->d = 1;						\
  ((struct S2 *) p)->d = p->d OP;			\
  int v = q->d >> SHIFT;				\
  p->d = 0;						\
  return v;						\
}

F (add, + HI, 0)
F (sub, - HI, 0)
F (and_hi, & ~HI, 0)
F (and_lo, & ~(D) 1, BITS)
F (ior_hi, | HI << 3, 0)
F (ior_lo, | 8, BITS)
F (xor_hi, ^ HI, 0)
F (xor_lo, ^ 1, BITS)

int
main (void)
{
  int (*fn[]) (struct S1 *, struct S1 *, struct S2 *)
    = { add, sub, and_hi, and_lo, ior_hi, ior_lo, xor_hi, xor_lo };
  void *p = __builtin_malloc (sizeof (struct S1) + sizeof (struct S2));
  struct S1 r;
  for (int i = 0; p && i < sizeof (fn) / sizeof (fn[0]); i++)
    if (fn[i] (p, &r, p) != 7)
      __builtin_abort ();
  return 0;
}
