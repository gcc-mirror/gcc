// P3666R5 - Bit-precise integers
// { dg-do compile { target c++11 } }
// { dg-options "-Wno-c++29-extensions" }
// { dg-require-effective-target bitint575 }

unsigned a[42];

unsigned
foo (unsigned _BitInt (532) x)
{
  return a[x];
}

unsigned
bar (unsigned *p, unsigned _BitInt (532) x)
{
  return p[x];
}

unsigned long long
baz (unsigned long long x, _BitInt (575) y)
{
  return x << y;
}
