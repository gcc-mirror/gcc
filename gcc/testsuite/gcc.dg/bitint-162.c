/* { dg-do compile { target bitint } } */
/* { dg-options "-O2 -fsanitize=signed-integer-overflow -Wno-psabi -Wno-scalar-storage-order" } */

#if __BITINT_MAXWIDTH__ >= 256
typedef unsigned _BitInt(256) B;
typedef _BitInt(256) S;
typedef int V __attribute__((vector_size (sizeof (B))));
typedef int V2 __attribute__((vector_size (2 * sizeof (B))));
struct R { B b; };
#if __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#define SSO "big-endian"
#else
#define SSO "little-endian"
#endif
struct __attribute__((scalar_storage_order (SSO))) RB { B b; };
union U { struct R r; struct RB rb; };

#define F(n, x) \
void									\
n (struct RB *p, B a, B b, int k, double d, S c, S e)			\
{									\
  union U w;								\
  w.r.b = (x);								\
  *p = w.rb;								\
}

F (f1, a * b)
F (f2, a << k)
F (f3, a >> k)
F (f4, a / b)
F (f5, a % b)
F (f6, (B) d)
F (f7, __builtin_bswapg (a))
F (f8, ({ B r; __builtin_mul_overflow (a, b, &r); r; }))
F (f9, (B) (c + e))
F (f10, (B) (c * e))

V
f11 (V2 *q)
{
  V2 v = *q;
  B b;
  V r;
  __builtin_memcpy (&b, &v, sizeof b);
  __builtin_memcpy (&r, &b, sizeof r);
  return r;
}
#endif
