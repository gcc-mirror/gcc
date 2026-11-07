// PR c++/125359
// { dg-additional-options "-fmodules -Os" }

// The explicit instantiation is emitted by the exporter, so refer to the clones
// that it publishes and not to a unified body, which it might not have.

import M;

int
main ()
{
  S<int> a (1), b (2);
  return a.n + b.n - 3;
}

// { dg-final { scan-assembler {_ZNW1M1SIiEC1Ei} } }
// { dg-final { scan-assembler-not {_ZNW1M1SIiEC4Ei} } }
