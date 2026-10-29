/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -march=x86-64-v4" } */

typedef unsigned __int128 u128;
typedef unsigned long long u64;

u128
foo (u128 x, u128 y, const u64 *p, int n)
{
  u64 a = p[0], b = p[1], c = p[2], d = p[3], e = p[4], f = p[5];
  u64 g = p[6], h = p[7], k = p[8], l = p[9];
  for (int i = 0; i < n; i++)
    {
      a += b ^ p[i];
      b += c ^ a;
      c += d ^ b;
      d += e ^ c;
      e += f ^ d;
      f += g ^ e;
      g += h ^ f;
      h += k ^ g;
      k += l ^ h;
      l += a ^ k;
    }
  return x + y + (a ^ b ^ c ^ d ^ e ^ f ^ g ^ h ^ k ^ l);
}

/* { dg-final { scan-assembler-not "pinsrq" } } */
/* { dg-final { scan-assembler-not "pextrq" } } */
