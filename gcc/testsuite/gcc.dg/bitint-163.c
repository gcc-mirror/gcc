/* { dg-do compile { target bitint } } */
/* { dg-options "-O2 -fgimple" } */

#if __BITINT_MAXWIDTH__ >= 256
typedef unsigned _BitInt(256) B;
typedef int V __attribute__((vector_size (sizeof (B))));
V v;
B b;

void __GIMPLE (ssa,startwith("bitintlower"))
f1 (V *q, B x)
{
  B a;
  B r;

  __BB(2):
  a_2 = __VIEW_CONVERT <B> (__MEM <V> (q_1(D)));
  r_4 = a_2 + x_3(D);
  b = r_4;
  return;
}

void __GIMPLE (ssa,startwith("bitintlower"))
f2 (B x)
{
  B a;
  B r;

  __BB(2):
  a_1 = __VIEW_CONVERT <B> (v);
  r_3 = a_1 * x_2(D);
  b = r_3;
  return;
}

void __GIMPLE (ssa,startwith("bitintlower"))
f3 (V *q, B x, int c)
{
  B a;
  B r;

  __BB(2):
  a_2 = __VIEW_CONVERT <B> (__MEM <V> (q_1(D)));
  if (c_4(D) != 0)
    goto __BB3;
  else
    goto __BB4;

  __BB(3):
  goto __BB4;

  __BB(4):
  r_5 = __PHI (__BB2: a_2, __BB3: x_3(D));
  b = r_5;
  return;
}
#endif
