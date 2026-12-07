/* { dg-do run { target bitint } } */
/* { dg-options "-O2 -Wno-psabi" } */

#if __BITINT_MAXWIDTH__ >= 256
#include "bitintext.h"

typedef int V __attribute__((vector_size (sizeof (unsigned _BitInt(256)))));
struct __attribute__((packed)) S { unsigned a : 3; unsigned _BitInt(256) b : 256; unsigned c : 5; } s;
struct T { unsigned _BitInt(256) a : 3; unsigned _BitInt(256) b : 225; } t;
struct U { unsigned _BitInt(256) b : 225; unsigned _BitInt(256) c : 31; } u;
struct R { unsigned _BitInt(256) b; };

[[gnu::noipa]] V
f1 (struct S *p)
{
  union { unsigned _BitInt(256) b; V v; } u = { .b = p->b };
  return u.v;
}

[[gnu::noipa]] V
f2 (struct T *p)
{
  unsigned _BitInt(225) b = p->b;
  V v;
  __builtin_memcpy (&v, &b, sizeof v);
  return v;
}

[[gnu::noipa]] V
f3 (struct U *p)
{
  unsigned _BitInt(225) b = p->b;
  V v;
  __builtin_memcpy (&v, &b, sizeof v);
  return v;
}

[[gnu::noipa]] void
f4 (struct S *p, V v)
{
  union { unsigned _BitInt(256) b; V v; } u = { .v = v };
  p->b = u.b;
}

[[gnu::noipa]] void
f5 (struct U *p, V v)
{
  unsigned _BitInt(225) b;
  __builtin_memcpy (&b, &v, sizeof b);
  p->b = b;
}

[[gnu::noipa]] struct R
f6 (unsigned _BitInt(256) b)
{
  return (struct R) { b };
}

[[gnu::noipa]] void
f7 (struct R *p, V v)
{
  union { unsigned _BitInt(256) b; V v; } u = { .v = v };
  *p = f6 (u.b);
}

struct A { int a[8]; };
union X { struct A a; struct R r; };

[[gnu::noipa]] void
init (struct A *a, int v)
{
  for (int i = 0; i < 8; i++)
    a->a[i] = v;
}

[[gnu::noipa]] void
f8 (struct S *p)
{
  struct A a;
  init (&a, -1);
  union X t;
  t.a = a;
  struct R r = t.r;
  p->b = r.b;
}

[[gnu::noipa]] void
f9 (unsigned _BitInt(256) *p)
{
  struct A a;
  init (&a, -1);
  union X t;
  t.a = a;
  struct R r = t.r;
  init (&a, 0);
  *p = r.b;
}

[[gnu::noipa]] void
f10 (unsigned _BitInt(256) *p)
{
  struct A a;
  init (&a, 1);
  union X t;
  t.a = a;
  struct R r = t.r;
  init (&a, 0);
  *p = r.b + 1;
}

[[gnu::noipa]] int
f11 (void)
{
  struct A a;
  init (&a, 1);
  union X t;
  t.a = a;
  struct R r = t.r;
  init (&a, 0);
  return r.b == 0;
}
#endif

int
main ()
{
#if __BITINT_MAXWIDTH__ >= 256
  unsigned _BitInt(256) x
    = 0xfedcba9876543210123456789abcdef0f0e1d2c3b4a5968778695a4b3c2d1e0fuwb;
  unsigned _BitInt(225) y = x, z;
  s.a = 5;
  s.b = x;
  s.c = 21;
  V v = f1 (&s);
  unsigned _BitInt(256) w;
  __builtin_memcpy (&w, &v, sizeof w);
  if (w != x)
    __builtin_abort ();
  t.a = 5;
  t.b = x;
  v = f2 (&t);
  __builtin_memcpy (&z, &v, sizeof z);
  if (z != y)
    __builtin_abort ();
  u.b = x;
  u.c = 0x5a5a5a5a;
  v = f3 (&u);
  __builtin_memcpy (&z, &v, sizeof z);
  BEXTC (z);
  if (z != y)
    __builtin_abort ();
  __builtin_memcpy (&v, &x, sizeof v);
  f4 (&s, v);
  if (s.a != 5 || s.b != x || s.c != 21)
    __builtin_abort ();
  __builtin_memcpy (&v, &y, sizeof y);
  f5 (&u, v);
  if (u.b != y || u.c != 0x5a5a5a5a)
    __builtin_abort ();
  struct R r;
  __builtin_memcpy (&v, &x, sizeof v);
  f7 (&r, v);
  if (r.b != x)
    __builtin_abort ();
  s.a = 5;
  s.c = 21;
  f8 (&s);
  if (s.a != 5 || s.b != (unsigned _BitInt(256)) -1 || s.c != 21)
    __builtin_abort ();
  f9 (&w);
  if (w != (unsigned _BitInt(256)) -1)
    __builtin_abort ();
  f10 (&w);
  if (w == 1)
    __builtin_abort ();
  if (f11 ())
    __builtin_abort ();
#endif
}
