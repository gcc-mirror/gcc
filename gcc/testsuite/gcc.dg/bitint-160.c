/* { dg-do compile { target bitint } } */
/* { dg-options "-O1 -fno-tree-forwprop -fno-tree-fre -Wno-psabi -Wno-scalar-storage-order" } */

#if __BITINT_MAXWIDTH__ >= 256
typedef int V __attribute__((vector_size (sizeof (unsigned _BitInt(256)))));
struct R { unsigned _BitInt(256) b; };
#if __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
#define SSO "big-endian"
#else
#define SSO "little-endian"
#endif
struct __attribute__((scalar_storage_order (SSO))) RB { unsigned _BitInt(256) b; };
union U { struct R r; struct RB rb; };

void
foo (struct RB *p, V v)
{
  union { V v; unsigned _BitInt(256) b; } u = { .v = v };
  union U w;
  w.r.b = u.b;
  *p = w.rb;
}
#endif
