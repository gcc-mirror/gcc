// P3666R5 - Bit-precise integers
// { dg-additional-options "-fmodules-ts -Wno-c++29-extensions" }
// { dg-require-effective-target bitint }

import bitint;

int
main ()
{
  A<5> a { 1wb };
  if (a.get (2wb) != 3wb)
    return 1;
  if (a.get (_BitInt(5) (-2)) != -1)
    return 2;
  if (qux<5> (3wb) != 5wb)
    return 3;
  if (uqux<9> (3uwb) != 2uwb)
    return 4;
  if (var<5> != _BitInt(6) (15))
    return 5;

  static_assert (var<5> == _BitInt(6) (15), "");
  static_assert (qux<4> (_BitInt(4) (4)) == _BitInt(4) (7), "");
  static_assert (uqux<10> (2uwb) == 1uwb, "");

  constexpr B b { -1wb, 117uwb };
  static_assert (b.a == -1 && b.b == 117, "");
  if (B { 37wb, 3uwb }.b != 3uwb)
    return 6;

  static_assert (static_cast<int> (ev) == 15, "");
  if (ev != E2)
    return 7;

  return 0;
}
